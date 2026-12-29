;;;; lib/ext4-mount.lisp -- an ext4 filesystem as one function, for a host to mount.
;;;;
;;;;   (ext4-filesystem fs &key read-only)  ->  (lambda (op path &rest args) ...)
;;;;
;;;; Modus routes CL's file functions (OPEN, PROBE-FILE, DIRECTORY, LOAD ...) through a
;;;; function of (OP PATH &rest ARGS) for each mounted filesystem, so on Modus
;;;;
;;;;   (modus-int::cab-mount "/Volumes/T420" (fs-ext4:ext4-filesystem (fs-ext4:ext4-open dev)))
;;;;
;;;; makes the volume files like any other.  Nothing here names Modus.  PATH is from the
;;;; filesystem's root ("/" for the root); the operations, as cl-smb's mount answers them:
;;;;   :exists PATH        T or NIL (PATH ending in "/" asks for a directory)
;;;;   :dir-p PATH         T or NIL
;;;;   :size PATH          bytes, -1 for none or a directory
;;;;   :mtime PATH         seconds since 1970 (0 for none)
;;;;   :read PATH          the whole file, an octet vector
;;;;   :parts PATH         T: a file is read by parts, not whole
;;;;   :read-part PATH POS N   (BYTES START END): the file's bytes from POS on are BYTES' from START
;;;;                       below END; none only at its end.  BYTES is good until the next operation.
;;;;   :create PATH        make it empty (and the directories above it); 0
;;;;   :write-byte PATH POS BYTE, :write-bytes PATH POS SEQ START END   bytes written
;;;;   :mkdir PATH         0 (directories above it too), -1 when it could not
;;;;   :unlink PATH        0, or -1 (a file, a symlink, or an empty directory)
;;;;   :rename FROM TO     0, or -1 (TO replaced, as rename(2) does)
;;;;   :readdir PATH       the names in a directory; SIGNALS for anything else
;;;; Paths follow symlinks, as a host's open(2) does, except :unlink and :rename, which
;;;; act on a final symlink itself.
;;;;
;;;; A writable mount does what Linux's mount does first: a journal left needing recovery
;;;; is replayed.  Each write is one transaction (see lib/ext4-write.lisp), so a write of
;;;; a buffer is atomic, and nothing is held back to be lost.  One operation at a time
;;;; runs (a lock, where the Lisp has SB-THREAD's).

(in-package #:fs-ext4)

(defun %make-lock ()
  (let ((make (and (find-package "SB-THREAD") (find-symbol "MAKE-MUTEX" "SB-THREAD"))))
    (and make (fboundp make) (funcall make :name "ext4-fs"))))

(defun %call-locked (lock fn)
  (if lock
      (let ((grab (find-symbol "GRAB-MUTEX" "SB-THREAD")) (release (find-symbol "RELEASE-MUTEX" "SB-THREAD")))
        (funcall grab lock)
        (unwind-protect (funcall fn) (funcall release lock)))
      (funcall fn)))

(defun %mount-norm (path)
  (let* ((p (if (and (plusp (length path)) (char= (char path 0) #\/)) path (concatenate 'string "/" path)))
         (n (length p)))
    (if (and (> n 1) (char= (char p (1- n)) #\/)) (subseq p 0 (1- n)) p)))

(defun %mount-mkdirs (fs path)
  "PATH and the directories above it, as directories."
  (unless (string= path "/")
    (let ((st (ext4-stat fs path)))
      (cond ((null st)
             (%mount-mkdirs fs (%split-parent path))
             (ext4-mkdir fs path))
            ((not (eq (getf st :type) :directory)) (error "ext4: ~s is not a directory" path))))))

(defparameter *ext4-mount-part* (* 1024 1024) "The fewest bytes read at once from a file read on from where the last part ended.")
(defparameter *ext4-mount-first-part* (* 64 1024) "The fewest when a read goes somewhere else: it may be all that is wanted there.")

(defun %mount-read-part (fs part path pos n)
  "(BYTES START END) for :READ-PART.  PART, (PATH FROM BYTES), is the last part read: kept until the mount writes."
  (destructuring-bind (kept from bytes) part
    (let ((here (equal path kept)))
      (unless (and here (<= from pos) (< pos (+ from (length bytes))))
        (let ((n (max n (if (and here (= pos (+ from (length bytes)))) *ext4-mount-part* *ext4-mount-first-part*))))
          (setf bytes (or (ext4-read-range fs path pos n) (error "ext4: no file ~s" path)) from pos
                (first part) path (second part) from (third part) bytes)))
      (list bytes (- pos from) (length bytes)))))

(defun %mount-op (fs read-only part op raw args)
  (let ((path (%mount-norm raw)))
    (flet ((st () (ignore-errors (ext4-stat fs path)))
           (writable () (when read-only (error "ext4: mounted read-only"))))
      (when (member op '(:create :write-byte :write-bytes :unlink :rename))
        (setf (first part) nil (third part) (%octets 0)))
      (ecase op
        (:exists (let ((s (st)))
                   (and s (or (eq (getf s :type) :directory)
                              (not (and (plusp (length raw)) (char= (char raw (1- (length raw))) #\/))))
                        t)))
        (:dir-p (eq (getf (st) :type) :directory))
        (:size (let ((s (st))) (if (and s (not (eq (getf s :type) :directory))) (getf s :size) -1)))
        (:mtime (or (getf (st) :mtime) 0))
        (:read (or (ext4-read-file fs path) (error "ext4: no file ~s" path)))
        (:parts t)
        (:read-part (%mount-read-part fs part path (first args) (second args)))
        (:readdir (let ((s (st)))
                    (unless (eq (getf s :type) :directory) (error "ext4: ~s is not a directory" path))
                    (mapcar #'first (ext4-directory fs path))))
        (:create (writable)
         (%mount-mkdirs fs (%split-parent path))
         (ext4-write-file fs path (%octets 0))
         0)
        (:write-byte (writable)
         (destructuring-bind (pos byte) args
           (ext4-write-range fs path pos (make-array 1 :element-type '(unsigned-byte 8) :initial-element byte))))
        (:write-bytes (writable)
         (destructuring-bind (pos seq start end) args
           (let ((v (%octets (- end start))))
             (replace v seq :start2 start :end2 end)
             (ext4-write-range fs path pos v))))
        (:mkdir (if read-only -1 (handler-case (progn (%mount-mkdirs fs path) 0) (error () -1))))
        (:unlink (if read-only -1 (handler-case (progn (ext4-delete fs path) 0) (error () -1))))
        (:rename (if read-only -1
                     (handler-case (progn (ext4-rename fs path (%mount-norm (first args))) 0) (error () -1))))))))

(defun ext4-filesystem (fs &key read-only)
  "A function of (OP PATH &rest ARGS) answering for FS (from EXT4-OPEN) in the file
   protocol above.  Unless READ-ONLY (or the device cannot write), a journal needing
   recovery is replayed now."
  (let ((read-only (or read-only (null (ext4-device-write (fs-dev fs)))))
        (lock (%make-lock)) (part (list nil 0 (%octets 0))))
    (when (and (not read-only) (eq (ext4-journal-state fs) :needs-recovery))
      (ext4-replay-journal fs))
    (lambda (op path &rest args)
      (%call-locked lock (lambda () (%mount-op fs read-only part op path args))))))
