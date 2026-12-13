;;;; test/write.lisp MODE IMAGE [OUTDIR] -- the writer on an image file, in place.
;;;;   replay: replay the image's journal to it; print the blocks written.
;;;;   files:  create and rewrite files (see OPS below); write each file's expected bytes
;;;;           to OUTDIR/N and a manifest OUTDIR/manifest ("N PATH" lines) for
;;;;           test/run-write.sh to check with debugfs.
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (load (merge-pathnames "../lib/ext4.lisp" (directory-namestring *load-truename*)))
  (load (merge-pathnames "../lib/ext4-write.lisp" (directory-namestring *load-truename*)))
  (load (merge-pathnames "../lib/ext4-resize.lisp" (directory-namestring *load-truename*))))
(defun slurp (p) (with-open-file (s p :element-type '(unsigned-byte 8))
                   (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
(defun spit (p v) (with-open-file (s p :element-type '(unsigned-byte 8) :direction :output :if-exists :supersede)
                    (write-sequence v s)))
(defun bytes (n seed)
  (let ((v (make-array n :element-type '(unsigned-byte 8))) (x seed))
    (dotimes (i n v) (setq x (mod (+ (* x 1103515245) 12345) 2147483648)) (setf (aref v i) (ldb (byte 8 16) x)))))
(defun file-device (path)
  "An ext4 device on the image file PATH, read and written in place."
  (let ((s (open path :direction :io :element-type '(unsigned-byte 8) :if-exists :overwrite)))
    (fs-ext4:make-ext4-device
     :read (lambda (off n) (let ((v (make-array n :element-type '(unsigned-byte 8))))
                             (file-position s off) (read-sequence v s) v))
     :write (lambda (off octets) (file-position s off) (write-sequence octets s))
     :flush (lambda () (finish-output s))
     :size (file-length s))))
(defun text (s) (fs-ext4::%utf8-octets s))
(let* ((args (member-if (lambda (a) (member a '("replay" "files" "shrink") :test #'string=)) sb-ext:*posix-argv*))
       (mode (first args)) (image (second args)) (out (third args))
       (fs (fs-ext4:ext4-open (file-device image))))
  (cond
    ((string= mode "shrink")             ; shrink IMAGE GROUPS|max
     (let* ((nb (cond ((string= out "max") (fs-ext4:ext4-largest-shrink fs))
                      ((char= (char out 0) #\=) (parse-integer out :start 1))
                      (t
                    (+ (fs-ext4::fs-first-data-block fs) (* (parse-integer out) (fs-ext4::fs-blocks-per-group fs))))))
            (plan (fs-ext4:ext4-shrink-plan fs nb)))
       (format t "PLAN ~s~%" plan)
       (unless (eq (first plan) :refused)
         (fs-ext4:ext4-shrink fs nb)
         (format t "SHRUNK ~d~%" nb))))
    ((string= mode "replay")
     (format t "REPLAYED ~d~%" (fs-ext4:ext4-replay-journal fs)))
    (t
     (let ((manifest nil) (k 0) (skipped 0))
       (flet ((put (path data)
                ;; an inline-data directory is refused (counted, not checked)
                (when (null (handler-case (fs-ext4:ext4-write-file fs path data)
                              (error (e) (if (search "inline data" (princ-to-string e))
                                             (progn (incf skipped) nil)
                                             (error e)))))
                  (return-from put))
                (let ((c (find path manifest :key #'cdr :test #'string=)))
                  (if c (setf (car c) data) (push (cons data path) manifest)))))
         (put "/new-small.txt" (text (format nil "small new file~%")))
         (put "/a/b/c/new-big.bin" (bytes 300000 1))
         (put "/empty-new" (bytes 0 2))
         (put "/unicode/ünï-新しい.txt" (text "unicode name"))
         (put "/many/entry-with-a-longish-name-9999" (text "into the htree"))
         (put "/many/zz-another" (bytes 5000 3))
         (put "/many/ünï-ßig-名前" (bytes 77 9))     ; high bytes: the signed-char hash
         (dotimes (i 40) (put (format nil "/many/more-~d" i) (bytes i (+ 300 i))))
         ;; enough long names to split htree leaves many times (the dx tail checksum)
         (dotimes (i 300) (put (format nil "/many/split-~d-~a" i (make-string 48 :initial-element #\s)) (bytes (mod i 7) (+ 900 i))))
         (put "/sizes/f1024" (bytes 9000 4))        ; existing, grows
         (put "/sizes/f300001" (bytes 10 5))        ; existing, shrinks
         (put "/sizes/f0" (bytes 70000 6))          ; existing empty, grows
         (put "/a/b/c/new-big.bin" (bytes 123457 7)) ; rewrite a file this run made
         (put "/sparse.bin" (bytes 4096 8))         ; existing with many extents
         (dotimes (i 120)                           ; a linear directory past one block
           (put (format nil "/empty-dir/a-rather-long-file-name-to-fill-blocks-~3,'0d" i) (bytes (* i 37) (+ 100 i)))))
       (dolist (m manifest)
         (spit (format nil "~a/~d" out k) (car m))
         (push (format nil "~d ~a" k (cdr m)) manifest)
         (incf k))
       (with-open-file (s (format nil "~a/manifest" out) :direction :output :if-exists :supersede :external-format :utf-8)
         (dolist (m manifest) (when (stringp m) (write-line m s))))
       (format t "WROTE ~d SKIPPED ~d~%" k skipped)))))
