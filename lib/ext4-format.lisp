;;;; lib/ext4-format.lisp -- making an ext4 filesystem (mkfs.ext4).
;;;;
;;;;   (ext4-format device &key bytes block-size label uuid inode-ratio journal-blocks
;;;;                            64bit metadata-csum)  -> an open filesystem on DEVICE
;;;;
;;;; What it makes, Linux mounts and e2fsck passes: extents, filetype, dir_index,
;;;; sparse_super, large_file, huge_file, dir_nlink, extra_isize, 256-byte inodes,
;;;; metadata_csum with a checksummed (v3) journal (or, with :METADATA-CSUM NIL, uninit_bg), and 64bit
;;;; when asked or past 2^32 blocks.  Not flex_bg or resize_inode: each group holds its
;;;; own bitmaps and inode table, and the descriptor table has no room reserved to grow.
;;;; The root directory, lost+found, and the journal (inode 8: mke2fs's sizes, or
;;;; JOURNAL-BLOCKS, 0 for none) are made.  Inode tables past group 0 are left as the
;;;; device had them (marked uninitialized, as mke2fs's lazy_itable_init does), so the
;;;; work is the metadata of every group, group 0's inode table, and the journal (zeroed).

(in-package #:fs-ext4)

(defun %default-journal-blocks (blocks)
  "mke2fs's journal size for a filesystem of BLOCKS (ext2fs_default_journal_size)."
  (cond ((< blocks 2048) 0) ((< blocks 32768) 1024) ((< blocks (* 256 1024)) 4096)
        ((< blocks (* 512 1024)) 8192) ((< blocks (* 4096 1024)) 16384)
        ((< blocks (* 8192 1024)) 32768) ((< blocks (* 16384 1024)) 65536)
        ((< blocks (* 32768 1024)) 131072) (t 262144)))

(defun %random-octets (n) (let ((v (%octets n))) (dotimes (i n v) (setf (aref v i) (random 256)))))

(defun %fmt-has-super-p (g) (or (<= g 1) (%power-of-p g 3) (%power-of-p g 5) (%power-of-p g 7)))

(defun ext4-format (device &key bytes (block-size 4096) (label "") uuid (inode-ratio 16384)
                                journal-blocks 64bit (metadata-csum t))
  "Make an empty ext4 filesystem on DEVICE (an EXT4-DEVICE that writes), BYTES long
   (default: the device's size).  Returns it opened."
  (let* ((bs block-size)
         (bytes (or bytes (ext4-device-size device) (error "ext4: how many bytes? (:BYTES)")))
         (fdb (if (= bs 1024) 1 0))
         (bpg (* 8 bs))
         (blocks (floor bytes bs))
         (64bit (or 64bit (>= blocks (expt 2 32))))
         (ds (if 64bit 64 32))
         (isize 256)
         (groups (ceiling (- blocks fdb) bpg))
         (gdtb (ceiling (* groups ds) bs)))
    (unless (member bs '(1024 2048 4096 8192 16384 32768 65536)) (error "ext4: block size ~d" bs))
    ;; a last group too small for its own metadata and some room: left off
    (let ((last (- blocks fdb (* (1- groups) bpg))))
      (when (and (> groups 1) (< last (+ 50 (if (%fmt-has-super-p (1- groups)) (+ 1 gdtb) 0) 2 (ceiling (* 8 isize) bs))))
        (decf groups) (setq blocks (+ fdb (* groups bpg)))))
    (when (< groups 1) (error "ext4: ~d bytes is too small" bytes))
    (let* ((inodes-wanted (max 16 (floor (* blocks bs) inode-ratio)))
           (per-block (floor bs isize))
           (ipg (min (* 8 bs) (* (lcm 8 per-block) (ceiling (ceiling inodes-wanted groups) (lcm 8 per-block)))))
           (itb (ceiling (* ipg isize) bs))
           (uuid (or uuid (%random-octets 16)))
           (now (%now))
           (sb (%octets 1024))
           (gds (make-array groups))
           (meta-end (make-array groups)))        ; first block after group G's metadata
      ;; ---- the superblock
      (%put32 sb 0 (* ipg groups))
      (%put32 sb 4 (ldb (byte 32 0) blocks)) (%put32 sb #x150 (ash blocks -32))
      (let ((r (floor blocks 20))) (%put32 sb 8 (ldb (byte 32 0) r)) (%put32 sb #x154 (ash r -32)))
      (%put32 sb #x14 fdb)
      (%put32 sb #x18 (1- (integer-length (floor bs 1024)))) (%put32 sb #x1C (1- (integer-length (floor bs 1024))))
      (%put32 sb #x20 bpg) (%put32 sb #x24 bpg) (%put32 sb #x28 ipg)
      (%put32 sb #x30 now) (%put16 sb #x36 #xFFFF) (%put16 sb #x38 #xEF53) (%put16 sb #x3A 1) (%put16 sb #x3C 1)
      (%put32 sb #x40 now) (%put32 sb #x4C 1)
      (%put32 sb #x54 11) (%put16 sb #x58 isize)
      (%put32 sb #x5C (logior #x8 #x20))                                   ; ext_attr dir_index
      (%put32 sb #x60 (logior +incompat-filetype+ +incompat-extents+ (if 64bit +incompat-64bit+ 0)))
      (%put32 sb #x64 (logior +ro-compat-sparse-super+ #x2 #x8 #x20 #x40
                              (if metadata-csum +ro-compat-metadata-csum+ +ro-compat-gdt-csum+)))
      (replace sb uuid :start1 #x68)
      (let ((l (%utf8-octets label))) (replace sb l :start1 #x78 :end2 (min 16 (length l))))
      (replace sb (%random-octets 16) :start1 #xEC)                         ; hash seed
      (setf (aref sb #xFC) 1)                                               ; half_md4
      (%put16 sb #xFE (if 64bit 64 0))
      (%put32 sb #x100 #x0C)                                                ; user_xattr acl
      (%put32 sb #x108 now)
      (%put16 sb #x15C 32) (%put16 sb #x15E 32)
      (%put32 sb #x160 1)                                                   ; signed hash, as x86
      (when metadata-csum (setf (aref sb #x175) 1))
      ;; ---- groups: [superblock + descriptors] block bitmap, inode bitmap, inode table
      (dotimes (g groups)
        (let* ((first (+ fdb (* g bpg)))
               (at (+ first (if (%fmt-has-super-p g) (+ 1 gdtb) 0)))
               (gd (%octets ds)))
          (flet ((field (lo hi width v)
                   (if (= width 32) (%put32 gd lo (ldb (byte 32 0) v)) (%put16 gd lo (ldb (byte 16 0) v)))
                   (when (= ds 64) (if (= width 32) (%put32 gd hi (ash v -32)) (%put16 gd hi (ash v -16))))))
            (field 0 #x20 32 at) (field 4 #x24 32 (+ at 1)) (field 8 #x28 32 (+ at 2))
            (field #x0E #x2E 16 ipg) (field #x1C #x32 16 ipg)
            (%put16 gd #x12 (if (zerop g) #x4 #x1)))                        ; ITABLE_ZEROED / INODE_UNINIT
          (setf (aref gds g) gd (aref meta-end g) (+ at 2 itb))
          (when (> (aref meta-end g) (min blocks (+ first bpg))) (error "ext4: group ~d has no room for its metadata" g))))
      ;; write a first version, open it, and let the writer's own code do the rest
      (let ((free 0))
        (dotimes (g groups)
          (let* ((first (+ fdb (* g bpg))) (n (min bpg (- blocks first)))
                 (bm (%octets bs)) (ibm (%octets bs)) (gd (aref gds g))
                 (used (- (aref meta-end g) first)))
            (dotimes (i used) (%set-bit bm i t))
            (loop for i from n below (* 8 bs) do (%set-bit bm i t))           ; past the end
            (loop for i from ipg below (* 8 bs) do (%set-bit ibm i t))
            (%put16 gd #x0C (ldb (byte 16 0) (- n used))) (when (= ds 64) (%put16 gd #x2C (ash (- n used) -16)))
            (incf free (- n used))
            (funcall (ext4-device-write device) (* bs (%u32 gd 0)) bm)
            (funcall (ext4-device-write device) (* bs (%u32 gd 4)) ibm)))
        (%put32 sb #x0C (ldb (byte 32 0) free)) (%put32 sb #x158 (ash free -32))
        (%put32 sb #x10 (* ipg groups)))
      ;; group 0's inode table, zeroed
      (let ((z (%octets (* bs (min itb 256)))))
        (loop for b from (+ 2 (%u32 (aref gds 0) 0)) below (+ 2 (%u32 (aref gds 0) 0) itb) by (min itb 256)
              do (funcall (ext4-device-write device) (* b bs)
                          (if (<= (+ b (min itb 256)) (+ 2 (%u32 (aref gds 0) 0) itb)) z
                              (%octets (* bs (- (+ 2 (%u32 (aref gds 0) 0) itb) b)))))))
      (funcall (ext4-device-write device) 1024 sb)
      (let ((table (%octets (* gdtb bs))))
        (dotimes (g groups) (replace table (aref gds g) :start1 (* g ds)))
        (funcall (ext4-device-write device) (* bs (1+ fdb)) table))
      (let ((fs (ext4-open device)))
        ;; checksums for what was written raw: bitmaps, descriptors, the superblock
        (dotimes (g groups)
          (let ((gd (copy-seq (%gd fs g))))
            (%bitmap-store fs g :block (%read-block fs (%gd-block-bitmap fs g)) gd)
            (%bitmap-store fs g :inode (%read-block fs (%gd-inode-bitmap fs g)) gd)
            (%gd-put fs g gd)))
        (%format-contents fs (or journal-blocks (%default-journal-blocks blocks)) now)
        (%format-backups fs)
        (%dev-flush fs)
        (ext4-open device)))))

(defun %format-contents (fs jblocks now)
  "Inodes 1-11 taken; the root (2), lost+found (11), and the journal (8)."
  (let* ((bs (fs-block-size fs)) (ft 2)
         (gd (copy-seq (%gd fs 0))) (ibm (%read-block fs (%gd-inode-bitmap fs 0))))
    (dotimes (i 11) (%set-bit ibm i t))
    (%gd-set-field fs gd #x0E #x2E 16 (- (fs-inodes-per-group fs) 11))
    (%gd-set-field fs gd #x1C #x32 16 (- (fs-inodes-per-group fs) 11))
    (%gd-set-field fs gd #x10 #x30 16 2)
    (%bitmap-store fs 0 :inode ibm gd)
    (%gd-put fs 0 gd)
    (%sb-add-free fs 0 -11)
    (flet ((dir (ino parent mode links nblocks extra)
             (let* ((in (%new-inode fs (logior #x4000 mode) 0 0 now links))
                    (runs (%alloc-blocks fs nblocks 0))
                    (pbs (loop for r in runs nconc (loop for k from 0 below (cdr r) collect (+ (car r) k)))))
               (%set-extents fs ino in (%merge-runs (loop for pb in pbs for lb from 0 collect (list lb pb 1 nil))))
               (%set-size in (* nblocks bs))
               (loop for pb in pbs for k from 0
                     do (let ((blk (%empty-dir-block fs)))
                          (when (zerop k)
                            (setq blk (%dir-insert-in-block fs blk (%utf8-octets ".") ino ft))
                            (setq blk (%dir-insert-in-block fs blk (%utf8-octets "..") parent ft))
                            (dolist (e extra) (setq blk (%dir-insert-in-block fs blk (%utf8-octets (car e)) (cdr e) ft))))
                          (%dir-block-put fs ino in pb blk)))
               (%inode-put fs ino in))))
      (dir 2 2 #o755 3 1 '(("lost+found" . 11)))
      (dir 11 2 #o700 2 (max 1 (ceiling 16384 bs)) nil))
    (when (plusp jblocks)
      (let* ((in (%new-inode fs (logior #x8000 #o600) 0 0 now 1))
             (runs (%alloc-blocks fs jblocks (floor (fs-groups fs) 2)))
             (lb 0) (extents nil))
        (dolist (r runs) (push (list lb (car r) (cdr r) nil) extents) (incf lb (cdr r)))
        (%set-extents fs 8 in (nreverse extents))
        (%set-size in (* jblocks bs))
        (%inode-put fs 8 in)
        ;; zeroed, then the journal superblock
        (let ((z (%octets (* bs 256))))
          (dolist (r runs)
            (loop for b from (car r) below (+ (car r) (cdr r)) by 256
                  do (%dev-write fs (* b bs) (if (<= (+ b 256) (+ (car r) (cdr r))) z (%octets (* bs (- (+ (car r) (cdr r)) b))))))))
        (let ((jsb (%octets bs)) (csum (%metadata-csum-p fs)))
          (%putbe32 jsb 0 +jbd2-magic+) (%putbe32 jsb 4 4)
          (%putbe32 jsb #x0C bs) (%putbe32 jsb #x10 jblocks) (%putbe32 jsb #x14 1) (%putbe32 jsb #x18 1)
          (%putbe32 jsb #x28 (logior (if csum +jbd2-feature-csum-v3+ 0)
                                     (if (logtest (fs-incompat fs) +incompat-64bit+) +jbd2-feature-64bit+ 0)))
          (replace jsb (ext4-uuid fs) :start1 #x30)
          (%putbe32 jsb #x40 1)
          (replace jsb (ext4-uuid fs) :start1 #x100)
          (when csum (setf (aref jsb #x50) 4) (%putbe32 jsb #xFC (ext4-crc32c jsb #xFFFFFFFF 0 1024)))
          (%dev-write fs (* (car (first runs)) bs) jsb))
        ;; the superblock: the journal, and a copy of its inode's block map
        (let ((sb (fs-sb fs)))
          (%put32 sb #x5C (logior (%u32 sb #x5C) +compat-has-journal+))
          (%put32 sb #xE0 8)
          (setf (aref sb #xFD) 1)
          (replace sb in :start1 #x10C :start2 #x28 :end2 (+ #x28 60))
          (%put32 sb (+ #x10C 60) (%u32 in #x6C)) (%put32 sb (+ #x10C 64) (%u32 in 4))
          (setf (fs-compat fs) (%u32 sb #x5C)))))
    (%sb-write fs)))

(defun %format-backups (fs)
  "Every group with a superblock copy gets this one and the descriptor table."
  (let* ((bs (fs-block-size fs))
         (gdt (loop for k from 0 below (%gdt-blocks fs (fs-groups fs)) collect (%read-block fs (+ (%gdt-block fs) k)))))
    (loop for g from 1 below (fs-groups fs)
          when (%group-has-super-p fs g)
            do (let* ((first (%group-first-block fs g)) (copy (copy-seq (fs-sb fs))) (b (%octets bs)))
                 (%put16 copy #x5A g)
                 (replace b (%sb-octets fs copy))
                 (%home-write fs first b)
                 (loop for blk in gdt for k from 1 do (%home-write fs (+ first k) blk))))))
