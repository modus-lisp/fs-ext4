;;;; lib/ext4-resize.lisp -- shrinking ext4 by whole block groups, offline.
;;;;
;;;;   (ext4-shrink-plan fs new-block-count)  -> a plist: what a shrink to NEW-BLOCK-COUNT
;;;;                                             would do, or :refused and why.
;;;;   (ext4-shrink fs new-block-count)       -> NEW-BLOCK-COUNT; the filesystem ends there.
;;;;   (ext4-largest-shrink fs)               -> the smallest block count EXT4-SHRINK takes.
;;;;
;;;; The shrink drops trailing block groups whose blocks and inodes are all free, apart
;;;; from those groups' own bitmaps and inode tables -- where flex_bg put those in a
;;;; group that stays, they are freed there.  Nothing is moved: a group holding a file's
;;;; data, or an inode in use, stops it (EXT4-LARGEST-SHRINK says how far it can go).
;;;; Also refused: a cut that is not on a group boundary, one that would change how many
;;;; blocks the descriptor table takes (the resize inode reserves the blocks after it),
;;;; meta_bg, bigalloc, and a journal that needs recovery (replay it first) or is mounted.
;;;;
;;;; The superblock and every backup of it and of the descriptors are rewritten; the
;;;; partition table is the caller's (the filesystem only ends earlier).

(in-package #:fs-ext4)

(defun %gdt-blocks (fs ngroups)
  (ceiling (* ngroups (fs-desc-size fs)) (fs-block-size fs)))

(defun %group-metadata (fs g)
  "Group G's own bitmaps and inode table, as ((START . LENGTH) ...)."
  (let ((itb (ceiling (* (fs-inodes-per-group fs) (fs-inode-size fs)) (fs-block-size fs))))
    (list (cons (%gd-block-bitmap fs g) 1) (cons (%gd-inode-bitmap fs g) 1)
          (cons (%gd-inode-table fs g) itb))))

(defun %group-of-block (fs b) (floor (- b (fs-first-data-block fs)) (fs-blocks-per-group fs)))

(defun %shrinkable-group-p (fs g new-groups)
  "NIL, or why group G cannot be dropped (cutting at NEW-GROUPS groups)."
  (let* ((gd (%gd fs g)) (ipg (fs-inodes-per-group fs)))
    (cond
      ((< (%gd-free-inodes fs gd) ipg) (format nil "group ~d has inodes in use" g))
      ((and (%group-has-super-p fs g) (> g 0)) (format nil "group ~d holds a superblock backup" g))
      (t
       ;; every used block of the group must be some dropped group's metadata: count the
       ;; group's metadata that lies inside it, against what its bitmap says is used
       (let* ((n (%group-block-count fs g))
              (used (- n (%gd-free-blocks fs gd)))
              (uninit (and (%uninit-bg-p fs) (logtest (%u16 gd #x12) +bg-block-uninit+))))
         (if uninit
             nil                        ; nothing allocated in it, by definition
             (let ((base (%group-first-block fs g)) (meta 0))
               (loop for h from new-groups below (fs-groups fs)
                     do (dolist (r (%group-metadata fs h))
                          (loop for b from (car r) below (+ (car r) (cdr r))
                                when (and (>= b base) (< b (+ base n))) do (incf meta))))
               (when (/= used meta)
                 (format nil "group ~d has ~d blocks of data" g (- used meta))))))))))

(defun ext4-shrink-plan (fs new-block-count)
  "What EXT4-SHRINK would do: (:groups OLD -> NEW :blocks OLD -> NEW :frees N) or
   (:refused REASON)."
  (let* ((bpg (fs-blocks-per-group fs)) (fdb (fs-first-data-block fs))
         (old-groups (fs-groups fs))
         (new-groups (floor (- new-block-count fdb) bpg)))
    (flet ((no (fmt &rest args) (return-from ext4-shrink-plan (list :refused (apply #'format nil fmt args)))))
      (unless (= new-block-count (+ fdb (* new-groups bpg)))
        (no "~d is not on a group boundary (groups are ~d blocks from ~d)" new-block-count bpg fdb))
      (unless (< 1 new-groups old-groups) (no "~d groups: nothing to drop, or too few left" new-groups))
      (when (logtest (fs-incompat fs) +incompat-meta-bg+) (no "meta_bg is not supported"))
      (when (member (fs-journal fs) '(:needs-recovery :in-use)) (no "the journal is ~(~a~)" (fs-journal fs)))
      (unless (= (%gdt-blocks fs new-groups) (%gdt-blocks fs old-groups))
        (no "the descriptor table would shrink from ~d to ~d blocks (not supported)"
            (%gdt-blocks fs old-groups) (%gdt-blocks fs new-groups)))
      (loop for g from new-groups below old-groups
            do (let ((why (%shrinkable-group-p fs g new-groups))) (when why (no "~a" why))))
      ;; metadata of dropped groups kept below the new end: its owner must have a bitmap
      (let ((frees 0))
        (loop for g from new-groups below old-groups
              do (dolist (r (%group-metadata fs g))
                   (when (< (car r) new-block-count)
                     (when (>= (+ (car r) (cdr r)) new-block-count) (no "group ~d's metadata straddles the cut" g))
                     (let ((owner (%group-of-block fs (car r))))
                       (when (and (%uninit-bg-p fs) (logtest (%gd-flags fs owner) +bg-block-uninit+))
                         (no "group ~d holds group ~d's metadata but has no block bitmap" owner g)))
                     (incf frees (cdr r)))))
        (list :groups old-groups new-groups :blocks (fs-block-count fs) new-block-count
              :frees frees :bytes-freed (* (- (fs-block-count fs) new-block-count) (fs-block-size fs)))))))

(defun ext4-largest-shrink (fs)
  "The smallest block count EXT4-SHRINK accepts (the current one if none is smaller)."
  (let ((best (fs-block-count fs)))
    (loop for ng from (1- (fs-groups fs)) downto 2
          for nb = (+ (fs-first-data-block fs) (* ng (fs-blocks-per-group fs)))
          do (if (eq (first (ext4-shrink-plan fs nb)) :refused) (return) (setq best nb)))
    best))

(defun ext4-shrink (fs new-block-count)
  "Drop the block groups past NEW-BLOCK-COUNT (see EXT4-SHRINK-PLAN for what is
   refused).  NEW-BLOCK-COUNT."
  (%check-writable fs)
  (let ((plan (ext4-shrink-plan fs new-block-count)))
    (when (eq (first plan) :refused) (error "ext4: cannot shrink: ~a" (second plan))))
  (let* ((old-groups (fs-groups fs))
         (new-groups (floor (- new-block-count (fs-first-data-block fs)) (fs-blocks-per-group fs)))
         (ipg (fs-inodes-per-group fs))
         (sb (fs-sb fs)))
    ;; 1. dropped groups' metadata inside kept groups: free
    (let ((runs nil))
      (loop for g from new-groups below old-groups
            do (dolist (r (%group-metadata fs g))
                 (when (< (car r) new-block-count) (push r runs))))
      (when runs (%mark-blocks fs runs nil)))
    ;; 2. their descriptors: zeroed
    (loop for g from new-groups below old-groups
          do (destructuring-bind (blk . off) (%gd-location fs g)
               (let ((b (%read-block fs blk)))
                 (fill b 0 :start off :end (+ off (fs-desc-size fs)))
                 (%write-block fs blk b))
               (remhash g (fs-gd-cache fs))))
    ;; 3. the superblock: sizes and free counts, recounted from the kept groups
    (let ((free-blocks 0) (free-inodes 0))
      (dotimes (g new-groups)
        (incf free-blocks (%gd-free-blocks fs (%gd fs g)))
        (incf free-inodes (%gd-free-inodes fs (%gd fs g))))
      (%put32 sb 4 (ldb (byte 32 0) new-block-count))
      (when (logtest (fs-incompat fs) +incompat-64bit+) (%put32 sb #x150 (ash new-block-count -32)))
      (%put32 sb 0 (* new-groups ipg))
      (%put32 sb #x0C (ldb (byte 32 0) free-blocks))
      (when (logtest (fs-incompat fs) +incompat-64bit+) (%put32 sb #x158 (ash free-blocks -32)))
      (%put32 sb #x10 free-inodes)
      ;; reserved blocks: the same share of the smaller filesystem
      (let* ((old (fs-block-count fs))
             (r (logior (%u32 sb 8) (if (logtest (fs-incompat fs) +incompat-64bit+) (ash (%u32 sb #x154) 32) 0)))
             (nr (floor (* r new-block-count) old)))
        (%put32 sb 8 (ldb (byte 32 0) nr))
        (when (logtest (fs-incompat fs) +incompat-64bit+) (%put32 sb #x154 (ash nr -32)))))
    (setf (fs-block-count fs) new-block-count (fs-groups fs) new-groups (fs-inode-count fs) (* new-groups ipg))
    (%sb-write fs)
    ;; 4. the backups: every kept group with a superblock copy gets this one and the table
    (let ((gdt (loop for k from 0 below (%gdt-blocks fs new-groups) collect (%read-block fs (+ (%gdt-block fs) k)))))
      (loop for g from 1 below new-groups
            when (%group-has-super-p fs g)
              do (let* ((first (%group-first-block fs g))
                        (bs (fs-block-size fs))
                        (copy (copy-seq sb)))
                   (%put16 copy #x5A g)
                   (when (%metadata-csum-p fs) (%put32 copy #x3FC (ext4-crc32c copy #xFFFFFFFF 0 #x3FC)))
                   ;; the copy is at the start of the group's first block (1 KB blocks: block 1 of
                   ;; the group counts from first-data-block, so FIRST is that block)
                   (let ((b (%read-block fs first)))
                     (replace b copy :start1 0)
                     (%write-block fs first b))
                   (loop for blk in gdt for k from 1
                         do (%dev-write fs (* (+ first k) bs) blk)))))
    (%dev-flush fs)
    new-block-count))
