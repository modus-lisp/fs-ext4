;;;; test/shrink-crash.lisp IMAGE BLOCKS SEED [CRASH-AT] -- a moving shrink to BLOCKS on a device
;;;; that holds writes back until a flush (as test/ops.lisp's), stopped at write or flush
;;;; CRASH-AT with a random part (SEED) of the held writes lost.  Prints "CRASHED n" or
;;;; "EVENTS n" (the run's count, when it finished).
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (dolist (f '("ext4" "ext4-write" "ext4-resize" "ext4-shrink-move"))
    (load (merge-pathnames (format nil "../lib/~a.lisp" f) (directory-namestring *load-truename*)))))
(defvar *rng*)
(define-condition crash (error) ())
(defvar *events* 0)
(defvar *crash-at* nil)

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


(let ((args (rest sb-ext:*posix-argv*)))
  (when (string= (first args) "--") (pop args))
  (destructuring-bind (image blocks seed &optional crash-at) args
    (setq *crash-at* (and crash-at (parse-integer crash-at)) *rng* (sb-ext:seed-random-state (parse-integer seed)))
    (handler-case
        (progn (fs-ext4:ext4-shrink (fs-ext4:ext4-open (crash-device image)) (parse-integer blocks) :move t)
               (format t "EVENTS ~d~%" *events*))
      (crash () (format t "CRASHED ~d~%" *events*)))))
