;;;; test/ops.lisp IMAGE LOG SEED NOPS [CRASH-AT] -- random operations under /t of an image.
;;;;
;;;; Makes /t, then NOPS operations picked with SEED from mkdir, write-file, write-range,
;;;; truncate, delete, rename, symlink and link, over a small set of names so they collide
;;;; (some fail, as they should: those are not logged).  LOG gets "BEGIN n" before each and
;;;; the operation itself after it succeeds, for test/model.py to apply to a real directory.
;;;;
;;;; The device holds writes since the last flush back, as a disk cache does.  With
;;;; CRASH-AT the machine stops at that write or flush (counting from 1): a random part of
;;;; the writes held back reaches the image, the rest is lost, and the run ends with
;;;; "CRASHED n" for the operation it was in.  Without, it ends "EVENTS e" (the count).
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (dolist (f '("ext4" "ext4-write" "ext4-resize"))
    (load (merge-pathnames (format nil "../lib/~a.lisp" f) (directory-namestring *load-truename*)))))

(defun bytes (n seed)
  (let ((v (make-array n :element-type '(unsigned-byte 8))) (x seed))
    (dotimes (i n v) (setq x (mod (+ (* x 1103515245) 12345) 2147483648)) (setf (aref v i) (ldb (byte 8 16) x)))))

(define-condition crash (error) ())
(defvar *events* 0)
(defvar *crash-at* nil)
(defvar *rng*)

(defun crash-device (path)
  (let ((s (open path :direction :io :element-type '(unsigned-byte 8) :if-exists :overwrite))
        (held nil))                       ; (OFFSET . OCTETS), newest first
    (labels ((apply-to-file (writes)
               (dolist (w (reverse writes)) (file-position s (car w)) (write-sequence (cdr w) s))
               (finish-output s))
             (event ()
               (incf *events*)
               (when (and *crash-at* (= *events* *crash-at*))
                 ;; a random part of what the cache held gets out
                 (apply-to-file (remove-if (lambda (w) (declare (ignore w)) (zerop (random 2 *rng*))) held))
                 (setq held nil)
                 (error 'crash))))
      (fs-ext4:make-ext4-device
       :read (lambda (off n)
               (let ((v (make-array n :element-type '(unsigned-byte 8))))
                 (file-position s off) (read-sequence v s)
                 (dolist (w (reverse held) v)
                   (let* ((wo (car w)) (wv (cdr w)) (we (+ wo (length wv)))
                          (s0 (max off wo)) (e0 (min (+ off n) we)))
                     (when (< s0 e0) (replace v wv :start1 (- s0 off) :start2 (- s0 wo) :end2 (- e0 wo)))))))
       :write (lambda (off octets) (event) (push (cons off (copy-seq octets)) held))
       :flush (lambda () (event) (apply-to-file held) (setq held nil))
       :size (file-length s)))))

(defvar *names* '("a" "b" "c" "dir1" "dir2" "longer-name-for-a-file" "x.txt" "ünï" "名前" "z"))
(defun pick (l) (nth (random (length l) *rng*) l))

(defun walk (fs path)
  "(PATH . TYPE) of PATH and everything below it."
  (cons (cons path :directory)
        (loop for (name type) in (fs-ext4:ext4-directory fs path)
              for p = (format nil "~a/~a" path name)
              append (if (eq type :directory) (walk fs p) (list (cons p type))))))

(defun main (image log seed nops)
  (let* ((*rng* (sb-ext:seed-random-state seed))
         (fs (fs-ext4:ext4-open (crash-device image)))
         (n 0))
    (with-open-file (out log :direction :output :if-exists :supersede :external-format :utf-8)
      (flet ((note (fmt &rest args) (apply #'format out fmt args) (terpri out) (finish-output out)))
        (handler-case
            (progn
              (note "BEGIN 0")
              (unless (fs-ext4:ext4-lookup fs "/t") (fs-ext4:ext4-mkdir fs "/t"))
              (note "mkdir /t")
              (loop for i from 1 to nops
                    do (setq n i)
                       (note "BEGIN ~d" i)
                       (let* ((all (walk fs "/t"))
                              (dirs (mapcar #'car (remove :directory all :key #'cdr :test-not #'eq)))
                              (files (mapcar #'car (remove :file all :key #'cdr :test-not #'eq)))
                              (anything (remove "/t" (mapcar #'car all) :test #'string=))
                              (new (format nil "~a/~a" (pick dirs) (pick *names*)))
                              (size (pick '(0 1 100 4095 4096 5000 70000 300000)))
                              (dseed (random 100000 *rng*)))
                         (handler-case
                             (ecase (random 9 *rng*)
                               (0 (fs-ext4:ext4-mkdir fs new) (note "mkdir ~a" new))
                               ((1 2) (let ((p (if (and files (zerop (random 2 *rng*))) (pick files) new)))
                                        (fs-ext4:ext4-write-file fs p (bytes size dseed))
                                        (note "write ~a ~d ~d" p size dseed)))
                               (3 (when files
                                    (let ((p (pick files)) (pos (random 80000 *rng*)) (len (pick '(1 10 4096 9000))))
                                      (fs-ext4:ext4-write-range fs p pos (bytes len dseed))
                                      (note "wrange ~a ~d ~d ~d" p pos len dseed))))
                               (4 (when files
                                    (let ((p (pick files)) (sz (pick '(0 1 4095 4097 100000))))
                                      (fs-ext4:ext4-truncate fs p sz) (note "trunc ~a ~d" p sz))))
                               (5 (when anything
                                    (let ((p (pick anything))) (fs-ext4:ext4-delete fs p) (note "delete ~a" p))))
                               (6 (when anything
                                    (let ((p (pick anything))) (fs-ext4:ext4-rename fs p new) (note "rename ~a ~a" p new))))
                               (7 (let ((target (if (zerop (random 2 *rng*)) "nowhere" (make-string 100 :initial-element #\q))))
                                    (fs-ext4:ext4-symlink fs new target) (note "symlink ~a ~a" new target)))
                               (8 (when files
                                    (let ((p (pick files))) (fs-ext4:ext4-link fs p new) (note "link ~a ~a" p new)))))
                           (crash (c) (error c))
                           (error (e) (note "# refused: ~a" e)))))
              (format t "EVENTS ~d~%" *events*))
          (crash () (format t "CRASHED ~d~%" n)))))))

(let ((args (rest sb-ext:*posix-argv*)))
  (when (string= (first args) "--") (pop args))
  (destructuring-bind (image log seed nops &optional crash-at) args
    (setq *crash-at* (and crash-at (parse-integer crash-at)))
    (main image log (parse-integer seed) (parse-integer nops))))
