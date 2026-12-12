;;;; test/format.lisp IMAGE BYTES [BLOCK-SIZE [64bit|plain|nojournal]] -- ext4-format onto an
;;;; image file (made sparse, BYTES long), then a few writes; prints "FORMATTED".
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (dolist (f '("ext4" "ext4-write" "ext4-resize" "ext4-format"))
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
  (destructuring-bind (image bytes &optional (bs "4096") (kind "")) args
    (let* ((fs (fs-ext4:ext4-format (file-device image) :bytes (parse-integer bytes) :block-size (parse-integer bs)
                                    :label "fs-ext4" :64bit (string= kind "64bit") :metadata-csum (string/= kind "plain")
                                    :journal-blocks (if (string= kind "nojournal") 0 nil))))
      (fs-ext4:ext4-mkdir fs "/hello")
      (fs-ext4:ext4-write-file fs "/hello/world.txt" (map '(vector (unsigned-byte 8)) #'char-code (format nil "hi~%")))
      (fs-ext4:ext4-symlink fs "/hello/link" "world.txt")
      (format t "FORMATTED~%"))))
