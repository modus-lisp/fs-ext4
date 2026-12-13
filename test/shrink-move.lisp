;;;; test/shrink-move.lisp IMAGE max|=BLOCKS|GROUPS -- a moving shrink of an image file, in place.
;;;; Prints the plan, progress, and "SHRUNK n" (or "REFUSED why").
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (dolist (f '("ext4" "ext4-write" "ext4-resize" "ext4-shrink-move"))
    (load (merge-pathnames (format nil "../lib/~a.lisp" f) (directory-namestring *load-truename*)))))
(defun file-device (path)
  (let ((s (open path :direction :io :element-type '(unsigned-byte 8) :if-exists :overwrite)))
    (fs-ext4:make-ext4-device
     :read (lambda (off n) (let ((v (make-array n :element-type '(unsigned-byte 8))))
                             (file-position s off) (read-sequence v s) v))
     :write (lambda (off octets) (file-position s off) (write-sequence octets s))
     :flush (lambda () (finish-output s))
     :size (file-length s))))
(let ((args (rest sb-ext:*posix-argv*)))
  (when (string= (first args) "--") (pop args))
  (destructuring-bind (image what) args
    (let* ((fs (fs-ext4:ext4-open (file-device image)))
           (nb (cond ((string= what "max") (fs-ext4:ext4-largest-shrink fs :move t))
                     ((char= (char what 0) #\=) (parse-integer what :start 1))
                     (t (+ (fs-ext4::fs-first-data-block fs) (* (parse-integer what) (fs-ext4::fs-blocks-per-group fs))))))
           (plan (fs-ext4:ext4-shrink-plan fs nb :move t)))
      (format t "PLAN ~s~%" plan) (finish-output)
      (if (eq (first plan) :refused)
          (format t "REFUSED ~a~%" (second plan))
          (let ((fs-ext4::*shrink-progress*
                  (lambda (step done total) (format t "  ~(~a~) ~d~@[/~d~]~%" step done total) (finish-output))))
            (fs-ext4:ext4-shrink fs nb :move t)
            (format t "SHRUNK ~d~%" nb))))))
