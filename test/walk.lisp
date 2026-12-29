;;;; test/walk.lisp IMAGE -- every entry of an ext2/3/4 image as "TYPE PATH SIZE CRC" lines
;;;; (CRC the crc32c of a file's bytes, a symlink's target, or 0), sorted; then a JOURNAL line.
;;;; test/run-oracle.sh compares it with the same listing of the tree the image was made from.
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (load (merge-pathnames "../lib/ext4.lisp" (directory-namestring *load-truename*))))
(defun slurp (p) (with-open-file (s p :element-type '(unsigned-byte 8))
                   (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
(defun file-device (path)
  (let ((s (open path :element-type '(unsigned-byte 8))))
    (fs-ext4:make-ext4-device :read (lambda (off n) (let ((v (make-array n :element-type '(unsigned-byte 8))))
                                                     (file-position s off) (read-sequence v s) v)))))
(defun crc (v) (logxor #xFFFFFFFF (fs-ext4:ext4-crc32c v)))
(let* ((fs (fs-ext4:ext4-open (file-device (car (last sb-ext:*posix-argv*))))) (lines nil))
  (labels ((walk (dir)
             (dolist (e (fs-ext4:ext4-directory fs dir))
               (destructuring-bind (name type ino) e
                 (declare (ignore ino))
                 (let ((p (concatenate 'string dir (if (string= dir "/") "" "/") name)))
                   (unless (string= p "/lost+found")
                     (case type
                       (:directory (push (format nil "d ~a 0 0" p) lines) (walk p))
                       (:symlink (let ((tg (fs-ext4:ext4-read-link fs p)))
                                   (push (format nil "l ~a ~d ~d" p (length (fs-ext4::%utf8-octets tg)) (crc (fs-ext4::%utf8-octets tg))) lines)))
                       (:file (let ((d (fs-ext4:ext4-read-file fs p)))
                                ;; by ranges, the same bytes
                                (loop with n = (length d) for at = 0 then (+ at k) for k = 1 then (+ (* 3 k) 1) while (< at n)
                                      do (unless (equalp (fs-ext4:ext4-read-range fs p at k) (subseq d at (min n (+ at k)))) (error "~a: range ~d ~d" p at k)))
                                (push (format nil "f ~a ~d ~d" p (length d) (crc d)) lines)))
                       (t (push (format nil "? ~a 0 0" p) lines)))))))))
    (walk "/"))
  (dolist (l (sort lines #'string<)) (write-line l))
  (format t "JOURNAL ~a~%" (fs-ext4:ext4-journal-state fs)))
