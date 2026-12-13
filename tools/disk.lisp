;;;; tools/disk.lisp DEVICE ACTION [ARGS...] -- fs-ext4 on a whole disk (a device or image file).
;;;;
;;;; The filesystem is MBR partition 1 unless PART=N is given as the first argument;
;;;; PART=0 is the whole device (an image of just a filesystem).
;;;;   info                    journal state, size, features, groups, the partition table
;;;;   replay                  replay the journal to the disk
;;;;   plan [--move] BLOCKS|max      what a shrink to BLOCKS would do (--move: move data and
;;;;                                 inodes out of the cut instead of needing it empty)
;;;;   shrink [--move] BLOCKS|max    shrink the filesystem (not the partition)
;;;;   cat PATH                a file's bytes to standard output
;;;;   put PATH LOCALFILE      write a file
;;;;   ls PATH, mkdir PATH, rm PATH, mv FROM TO, ln -s TARGET PATH
;;;;   format [BLOCK-SIZE [LABEL]]   make an empty ext4 filesystem there
;;;;   mbr-resize N SECTORS    set partition N's size in the MBR
;;;;   mbr-add N START SECTORS TYPE   add partition N (TYPE hex, e.g. EF)
;;;;   mbr-del N               clear partition N's MBR entry
;;;; Run: modus --script tools/disk.lisp /dev/sda info   (or sbcl --script ...)
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (dolist (f '("../lib/ext4.lisp" "../lib/ext4-write.lisp" "../lib/ext4-resize.lisp" "../lib/ext4-shrink-move.lisp" "../lib/ext4-format.lisp"))
    (load (merge-pathnames f (directory-namestring *load-truename*)))))

(defun disk-open (path &optional write)
  (if write
      (open path :direction :io :element-type '(unsigned-byte 8) :if-exists :overwrite)
      (open path :element-type '(unsigned-byte 8))))

(defun disk-read (s off n)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (file-position s off)
    (let ((got (read-sequence v s))) (unless (= got n) (error "short read: ~d of ~d at ~d" got n off)))
    v))

(defun mbr-parts (mbr)
  (loop for i from 0 below 4
        for o = (+ 446 (* 16 i))
        collect (list (1+ i) (aref mbr (+ o 4)) (fs-ext4::%u32 mbr (+ o 8)) (fs-ext4::%u32 mbr (+ o 12))
                      (= (aref mbr o) #x80))))

(defun part-device (s part write)
  "An ext4 device on partition PART of the open disk S."
  (let* ((mbr (disk-read s 0 512))
         (p (if (zerop part)
                (list 0 0 0 (floor (file-length s) 512))
                (or (find part (mbr-parts mbr) :key #'first) (error "no partition ~d" part))))
         (base (* 512 (third p))))
    (unless (or (zerop part) (= (fs-ext4::%u16 mbr 510) #xAA55)) (error "no MBR"))
    (fs-ext4:make-ext4-device
     :read (lambda (off n) (disk-read s (+ base off) n))
     :write (and write (lambda (off octets) (file-position s (+ base off)) (write-sequence octets s)))
     :flush (and write (lambda () (finish-output s)))
     :size (* 512 (fourth p)))))

(defun hex (n) (format nil "~x" n))

(let* ((args (rest sb-ext:*posix-argv*))
       (part 1))
  (when (and args (eql 0 (search "PART=" (first args))))
    (setq part (parse-integer (first args) :start 5) args (rest args)))
  (destructuring-bind (dev action &rest more) args
    (let* ((write (member action '("replay" "shrink" "put" "mbr-resize" "mbr-add" "mbr-del" "mkdir" "rm" "mv" "ln" "format") :test #'string=))
           (s (disk-open dev write)))
      (flet ((fs () (fs-ext4:ext4-open (part-device s part write))))
        (cond
          ((string= action "info")
           (let ((fs (fs)))
             (format t "partitions ~s~%" (mbr-parts (disk-read s 0 512)))
             (format t "journal ~a ~s~%" (fs-ext4:ext4-journal-state fs) (fs-ext4::fs-journal-info fs))
             (format t "blocks ~d groups ~d block-size ~d free-blocks ~d~%" (fs-ext4::fs-block-count fs)
                     (fs-ext4::fs-groups fs) (fs-ext4:ext4-block-size fs) (fs-ext4::%sb-free-blocks fs))
             (format t "features ~{~a~^ ~}~%" (mapcar #'hex (fs-ext4:ext4-features fs)))
             (format t "root ~{~a~^ ~}~%" (mapcar #'first (fs-ext4:ext4-directory fs "/")))))
          ((string= action "replay")
           (let ((fs (fs)))
             (format t "replayed ~d blocks~%" (fs-ext4:ext4-replay-journal fs))
             (format t "journal now ~a~%" (fs-ext4:ext4-journal-state (fs-ext4:ext4-open (part-device s part nil))))))
          ((or (string= action "plan") (string= action "shrink"))
           (let* ((fs (fs)) (move (equal (first more) "--move")) (a (if move (second more) (first more)))
                  (n (if (string= a "max") (fs-ext4:ext4-largest-shrink fs :move move) (parse-integer a))))
             (format t "~s~%" (fs-ext4:ext4-shrink-plan fs n :move move))
             (when (string= action "shrink")
               (finish-output)
               (let* ((last nil) (t0 (get-universal-time))
                      (fs-ext4::*shrink-progress*
                        ;; a line when the step or its whole percent changes
                        (lambda (step done total)
                          (let ((key (list step (and total (plusp total) (floor (* 100 done) total)))))
                            (unless (equal key last)
                              (setq last key)
                              (format t "~ds ~(~a~) ~d~@[/~d~]~%" (- (get-universal-time) t0) step done total)
                              (finish-output))))))
                 (format t "shrunk to ~d blocks~%" (fs-ext4:ext4-shrink fs n :move move))))))
          ((string= action "cat")
           (let ((d (fs-ext4:ext4-read-file (fs) (first more))))
             (unless d (error "no file ~a" (first more)))
             (write-string (map 'string #'code-char d))))
          ((string= action "put")
           (let ((data (with-open-file (i (second more) :element-type '(unsigned-byte 8))
                         (let ((v (make-array (file-length i) :element-type '(unsigned-byte 8)))) (read-sequence v i) v))))
             (format t "inode ~d~%" (fs-ext4:ext4-write-file (fs) (first more) data))))
          ((string= action "ls")
           (dolist (e (fs-ext4:ext4-directory (fs) (or (first more) "/")))
             (format t "~10a ~8d ~a~%" (second e) (third e) (first e))))
          ((string= action "mkdir") (format t "inode ~d~%" (fs-ext4:ext4-mkdir (fs) (first more))))
          ((string= action "rm") (fs-ext4:ext4-delete (fs) (first more)))
          ((string= action "mv") (fs-ext4:ext4-rename (fs) (first more) (second more)))
          ((string= action "ln") (format t "inode ~d~%" (fs-ext4:ext4-symlink (fs) (third more) (second more))))
          ((string= action "format")
           (let ((fs (fs-ext4:ext4-format (part-device s part t) :block-size (if more (parse-integer (first more)) 4096)
                                          :label (or (second more) ""))))
             (format t "made: ~d blocks of ~d, ~d groups~%" (fs-ext4::fs-block-count fs) (fs-ext4:ext4-block-size fs) (fs-ext4::fs-groups fs))))
          ((string= action "mbr-del")
           (let* ((mbr (disk-read s 0 512)) (o (+ 446 (* 16 (1- (parse-integer (first more)))))))
             (fill mbr 0 :start o :end (+ o 16))
             (file-position s 0) (write-sequence mbr s) (finish-output s)
             (format t "partitions ~s~%" (mbr-parts (disk-read s 0 512)))))
          ((or (string= action "mbr-resize") (string= action "mbr-add"))
           (let* ((mbr (disk-read s 0 512)) (n (parse-integer (first more))) (o (+ 446 (* 16 (1- n)))))
             (if (string= action "mbr-resize")
                 (fs-ext4::%put32 mbr (+ o 12) (parse-integer (second more)))
                 (progn
                   (unless (zerop (aref mbr (+ o 4))) (error "partition ~d is in use" n))
                   (fill mbr 0 :start o :end (+ o 16))
                   ;; CHS fields: the "use LBA" marker (FE FF FF)
                   (setf (aref mbr (+ o 1)) #xFE (aref mbr (+ o 2)) #xFF (aref mbr (+ o 3)) #xFF
                         (aref mbr (+ o 5)) #xFE (aref mbr (+ o 6)) #xFF (aref mbr (+ o 7)) #xFF
                         (aref mbr (+ o 4)) (parse-integer (fourth more) :radix 16))
                   (fs-ext4::%put32 mbr (+ o 8) (parse-integer (second more)))
                   (fs-ext4::%put32 mbr (+ o 12) (parse-integer (third more)))))
             (file-position s 0) (write-sequence mbr s) (finish-output s)
             (format t "partitions ~s~%" (mbr-parts (disk-read s 0 512))))))
        (finish-output s)
        (close s)))))
