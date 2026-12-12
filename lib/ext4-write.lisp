;;;; lib/ext4-write.lisp -- writing ext4: journal replay to the device, and files.
;;;;
;;;;   (ext4-replay-journal fs)            -> the number of blocks written.  Writes the
;;;;                                          journal's committed blocks where they
;;;;                                          belong and marks the journal empty, as a
;;;;                                          mount (or e2fsck) would.
;;;;   (ext4-write-file fs path octets &key mode uid gid mtime)
;;;;                                       -> the file's inode number.  Creates the
;;;;                                          regular file PATH in an existing directory,
;;;;                                          or replaces the contents of the one there.
;;;;
;;;; The device needs a WRITE function (see MAKE-EXT4-DEVICE); an octet vector is
;;;; written in place.  Writing refuses a filesystem whose journal needs recovery
;;;; (replay it first) or is in use (mounted).
;;;;
;;;; What it keeps right: block and inode bitmaps, group descriptors and the superblock's
;;;; free counts, and every checksum metadata_csum (or the older gdt_csum) asks for --
;;;; inodes, descriptors, bitmaps, directory blocks, the superblock and the journal's.
;;;; A file is written as extents held in the inode (up to 4 runs of blocks), so the
;;;; filesystem needs the extents feature.  A name goes into the first directory block
;;;; with room (for an htree directory, the leaf its half-MD4 hash selects); a linear
;;;; directory grows by a block when it is full, an htree leaf that is full is an error.
;;;;
;;;; Not journalled: the blocks are written in an order that keeps a cut-off write
;;;; to a leak (data, then bitmaps and counts, then the inode, then the name), the order
;;;; ext2 relied on.

(in-package #:fs-ext4)

;;; ---- the device ------------------------------------------------------------------------

(defun %dev-write (fs off octets)
  (let ((w (ext4-device-write (fs-dev fs))))
    (unless w (error "ext4: the device is read-only (no :write function)"))
    (funcall w off octets)))

(defun %dev-flush (fs)
  (let ((f (ext4-device-flush (fs-dev fs)))) (when f (funcall f))))

(defun %write-block (fs b octets)
  (%dev-write fs (* b (fs-block-size fs)) octets))

(defun %check-writable (fs)
  (case (fs-journal fs)
    (:needs-recovery (error "ext4: the journal needs recovery; EXT4-REPLAY-JOURNAL first"))
    (:in-use (error "ext4: the filesystem is mounted (its journal is in use)")))
  (unless (ext4-device-write (fs-dev fs)) (error "ext4: the device is read-only (no :write function)")))

(defun %metadata-csum-p (fs) (logtest (fs-ro-compat fs) +ro-compat-metadata-csum+))

;;; ---- the superblock ----------------------------------------------------------------------

(defun %sb-write (fs)
  "Write FS's superblock (the primary copy), checksummed."
  (let ((sb (fs-sb fs)))
    (when (%metadata-csum-p fs)
      (%put32 sb #x3FC (ext4-crc32c sb #xFFFFFFFF 0 #x3FC)))
    (%dev-write fs 1024 sb)))

(defun %sb-free-blocks (fs)
  (logior (%u32 (fs-sb fs) #x0C)
          (if (logtest (fs-incompat fs) +incompat-64bit+) (ash (%u32 (fs-sb fs) #x158) 32) 0)))

(defun %sb-add-free (fs dblocks dinodes)
  (let ((sb (fs-sb fs)) (fb (+ (%sb-free-blocks fs) dblocks)))
    (%put32 sb #x0C (ldb (byte 32 0) fb))
    (when (logtest (fs-incompat fs) +incompat-64bit+) (%put32 sb #x158 (ash fb -32)))
    (%put32 sb #x10 (+ (%u32 sb #x10) dinodes))))

;;; ---- the journal -------------------------------------------------------------------------

(defun ext4-replay-journal (fs)
  "Write the journal's committed blocks to the device, then mark the journal empty and
   clear the superblock's RECOVER flag.  The number of blocks written (0 when there was
   nothing to replay)."
  (case (fs-journal fs)
    (:in-use (error "ext4: the filesystem is mounted (its journal is in use)"))
    (:needs-recovery nil)
    (t (return-from ext4-replay-journal 0)))
  (let* ((overlay (fs-overlay fs)) (n 0)
         (info (fs-journal-info fs))
         (jsb-block (getf info :jsb-block))
         (bs (fs-block-size fs)))
    (unless (ext4-device-write (fs-dev fs)) (error "ext4: the device is read-only (no :write function)"))
    ;; 1. the blocks, in block order
    (let ((blocks nil))
      (maphash (lambda (b v) (declare (ignore v)) (push b blocks)) overlay)
      (dolist (b (sort blocks #'<))
        (%write-block fs b (gethash b overlay))
        (incf n)))
    (%dev-flush fs)
    ;; 2. the journal's superblock: empty, the next transaction's sequence
    (let ((jsb (%dev-read fs (* jsb-block bs) bs)))
      (%putbe32 jsb #x1C 0)
      (%putbe32 jsb #x18 (logand (1+ (getf info :next-sequence)) #xFFFFFFFF))
      (when (and (>= (%be32 jsb 4) 4)
                 (logtest (%be32 jsb #x28) (logior +jbd2-feature-csum-v2+ +jbd2-feature-csum-v3+)))
        (%putbe32 jsb #xFC 0)
        (%putbe32 jsb #xFC (ext4-crc32c jsb #xFFFFFFFF 0 1024)))
      (%dev-write fs (* jsb-block bs) jsb))
    (%dev-flush fs)
    ;; 3. the superblock (the journal's copy of it, where it had one, is FS-SB now)
    (setf (fs-incompat fs) (logandc2 (fs-incompat fs) +incompat-recover+))
    (%put32 (fs-sb fs) 96 (fs-incompat fs))
    (%sb-write fs)
    (%dev-flush fs)
    (setf (fs-overlay fs) nil (fs-journal fs) :clean)
    (clrhash (fs-gd-cache fs))
    n))

;;; ---- group descriptors -------------------------------------------------------------------

(defvar *crc16-table*
  (let ((tab (make-array 256)))
    (dotimes (i 256 tab)
      (let ((c i))
        (dotimes (k 8) (setq c (if (logbitp 0 c) (logxor (ash c -1) #xA001) (ash c -1))))
        (setf (aref tab i) c)))))

(defun %crc16 (crc octets &optional (start 0) (end (length octets)))
  (loop for i from start below end
        do (setq crc (logxor (ash crc -8) (aref *crc16-table* (logand (logxor crc (aref octets i)) #xFF)))))
  crc)

(defun %gd-csum (fs g gd)
  "Descriptor checksum for group G: crc32c (metadata_csum) or crc16 (gdt_csum), or NIL."
  (let ((ds (fs-desc-size fs)))
    (cond ((%metadata-csum-p fs)
           (let ((c (copy-seq gd)))
             (%put16 c #x1E 0)
             (logand (ext4-crc32c c (%crc32c-u32 g (fs-csum-seed fs))) #xFFFF)))
          ((logtest (fs-ro-compat fs) +ro-compat-gdt-csum+)
           (let* ((crc (%crc16 #xFFFF (ext4-uuid fs)))
                  (le (%octets 4)))
             (%put32 le 0 g)
             (setq crc (%crc16 crc le))
             (setq crc (%crc16 crc gd 0 #x1E))
             (when (> ds 32) (setq crc (%crc16 crc gd #x20 ds)))
             crc))
          (t nil))))

(defun %gd-put (fs g gd)
  "Store descriptor octets GD as group G's: checksum, write its block, cache it."
  (let ((c (%gd-csum fs g gd)))
    (when c (%put16 gd #x1E c)))
  (destructuring-bind (blk . off) (%gd-location fs g)
    (let ((b (%read-block fs blk)))
      (replace b gd :start1 off)
      (%write-block fs blk b)))
  (setf (gethash g (fs-gd-cache fs)) gd))

(defun %gd-set-field (fs gd lo-off hi-off width value)
  (if (= width 32) (%put32 gd lo-off (ldb (byte 32 0) value)) (%put16 gd lo-off (ldb (byte 16 0) value)))
  (when (and hi-off (>= (fs-desc-size fs) 64))
    (if (= width 32) (%put32 gd hi-off (ash value -32)) (%put16 gd hi-off (ash value -16)))))

(defun %gd-flags (fs g) (%u16 (%gd fs g) #x12))
(defconstant +bg-inode-uninit+ #x1)
(defconstant +bg-block-uninit+ #x2)

(defun %gd-free-blocks (fs gd) (%gd-field fs gd #x0C #x2C 16))
(defun %gd-free-inodes (fs gd) (%gd-field fs gd #x0E #x2E 16))
(defun %gd-used-dirs (fs gd) (%gd-field fs gd #x10 #x30 16))
(defun %gd-itable-unused (fs gd) (%gd-field fs gd #x1C #x32 16))

(defun %uninit-bg-p (fs)
  (or (%metadata-csum-p fs) (logtest (fs-ro-compat fs) +ro-compat-gdt-csum+)))

;;; ---- bitmaps -----------------------------------------------------------------------------

(defun %bitmap-csum (fs bitmap nbits)
  (ext4-crc32c bitmap (fs-csum-seed fs) 0 (floor nbits 8)))

(defun %bitmap-store (fs g kind bitmap gd)
  "Write group G's KIND (:block or :inode) bitmap and put its checksum in GD."
  (%write-block fs (if (eq kind :block) (%gd-block-bitmap fs g) (%gd-inode-bitmap fs g)) bitmap)
  (when (%metadata-csum-p fs)
    (let ((c (%bitmap-csum fs bitmap (if (eq kind :block) (fs-blocks-per-group fs) (fs-inodes-per-group fs)))))
      (if (eq kind :block)
          (progn (%put16 gd #x18 (logand c #xFFFF))
                 (when (>= (fs-desc-size fs) 64) (%put16 gd #x38 (ash c -16))))
          (progn (%put16 gd #x1A (logand c #xFFFF))
                 (when (>= (fs-desc-size fs) 64) (%put16 gd #x3A (ash c -16))))))))

(defun %bit (bm i) (logbitp (logand i 7) (aref bm (ash i -3))))
(defun %set-bit (bm i on)
  (setf (aref bm (ash i -3))
        (if on (logior (aref bm (ash i -3)) (ash 1 (logand i 7)))
            (logandc2 (aref bm (ash i -3)) (ash 1 (logand i 7))))))

(defun %group-block-count (fs g)
  (min (fs-blocks-per-group fs) (- (fs-block-count fs) (%group-first-block fs g))))

;;; ---- block allocation --------------------------------------------------------------------

(defun %free-runs-in-group (fs g bm want)
  "Free runs (START . LENGTH) of group G's bitmap BM, as absolute blocks; stops once a run
   of WANT is found (returning just that one)."
  (let ((n (%group-block-count fs g)) (base (%group-first-block fs g)) (runs nil) (i 0))
    (loop while (< i n)
          do (if (%bit bm i)
                 (incf i)
                 (let ((s i))
                   (loop while (and (< i n) (not (%bit bm i)) (< (- i s) 32768)) do (incf i))
                   (when (>= (- i s) want) (return-from %free-runs-in-group (list (cons (+ base s) want))))
                   (push (cons (+ base s) (- i s)) runs))))
    runs))

(defun %alloc-blocks (fs n goal-group)
  "Allocate N blocks, as few runs as can be: ((START . LENGTH) ...), in block order.
   Marks them used in the bitmaps, descriptors and superblock."
  (when (zerop n) (return-from %alloc-blocks nil))
  (let ((groups (loop for k from 0 below (fs-groups fs) collect (mod (+ goal-group k) (fs-groups fs))))
        (chosen nil) (left n))
    ;; first a group with one run that holds them all; else the biggest runs anywhere
    (flet ((usable (g) (not (and (%uninit-bg-p fs) (logtest (%gd-flags fs g) +bg-block-uninit+))))
           (bitmap (g) (%read-block fs (%gd-block-bitmap fs g))))
      (dolist (g groups)
        (when (and (usable g) (>= (%gd-free-blocks fs (%gd fs g)) n))
          (let ((r (%free-runs-in-group fs g (bitmap g) n)))
            (when (and r (= (cdr (first r)) n)) (setq chosen (list (first r)) left 0) (return)))))
      (when (plusp left)
        (let ((all nil))
          (dolist (g groups)
            (when (and (usable g) (plusp (%gd-free-blocks fs (%gd fs g))))
              (setq all (append (%free-runs-in-group fs g (bitmap g) (1+ (fs-blocks-per-group fs))) all))))
          (setq all (sort all #'> :key #'cdr))
          (loop while (and (plusp left) all)
                do (let ((r (pop all)))
                     (push (cons (car r) (min left (cdr r))) chosen)
                     (decf left (min left (cdr r)))))
          (when (plusp left) (error "ext4: no room for ~d blocks" n)))))
    (%mark-blocks fs chosen t)
    (sort chosen #'< :key #'car)))

(defun %mark-blocks (fs runs used)
  "Set (USED t) or clear the bitmap bits of RUNS ((START . LENGTH) ...), keeping the
   descriptors' and superblock's free counts."
  (let ((by-group (make-hash-table)) (total 0))
    (dolist (r runs)
      (loop for b from (car r) below (+ (car r) (cdr r))
            do (push b (gethash (floor (- b (fs-first-data-block fs)) (fs-blocks-per-group fs)) by-group))))
    (maphash
     (lambda (g blocks)
       (let* ((gd (copy-seq (%gd fs g))) (bm (%read-block fs (%gd-block-bitmap fs g)))
              (base (%group-first-block fs g)) (k 0))
         (dolist (b blocks)
           (let ((i (- b base)))
             (unless (eq (%bit bm i) used) (%set-bit bm i used) (incf k))))
         (%gd-set-field fs gd #x0C #x2C 16 (+ (%gd-free-blocks fs gd) (if used (- k) k)))
         (%bitmap-store fs g :block bm gd)
         (%gd-put fs g gd)
         (incf total (if used (- k) k))))
     by-group)
    (%sb-add-free fs total 0)))

;;; ---- inode allocation ----------------------------------------------------------------------

(defun %alloc-inode (fs goal-group directory)
  "A free inode number, marked used (and counted, as a directory when DIRECTORY)."
  (let ((ipg (fs-inodes-per-group fs)) (first-ino (if (zerop (%u32 (fs-sb fs) 76)) 11 (%u32 (fs-sb fs) 84))))
    (dotimes (k (fs-groups fs) (error "ext4: no free inodes"))
      (let* ((g (mod (+ goal-group k) (fs-groups fs))) (gd (copy-seq (%gd fs g))))
        (when (and (plusp (%gd-free-inodes fs gd))
                   (not (and (%uninit-bg-p fs) (logtest (%u16 gd #x12) +bg-inode-uninit+))))
          (let* ((bm (%read-block fs (%gd-inode-bitmap fs g)))
                 (used-limit (if (%uninit-bg-p fs) (- ipg (%gd-itable-unused fs gd)) ipg))
                 (idx (or (loop for i from 0 below used-limit
                                when (and (not (%bit bm i)) (>= (+ (* g ipg) i 1) first-ino)) return i)
                          ;; past the initialized part: take the next slot, one more in use
                          (and (< used-limit ipg) (not (%bit bm used-limit)) used-limit))))
            (when idx
              (%set-bit bm idx t)
              (%gd-set-field fs gd #x0E #x2E 16 (1- (%gd-free-inodes fs gd)))
              (when directory (%gd-set-field fs gd #x10 #x30 16 (1+ (%gd-used-dirs fs gd))))
              (when (and (%uninit-bg-p fs) (>= idx used-limit))
                (%gd-set-field fs gd #x1C #x32 16 (- ipg (1+ idx))))
              (%bitmap-store fs g :inode bm gd)
              (%gd-put fs g gd)
              (%sb-add-free fs 0 -1)
              (return (+ (* g ipg) idx 1)))))))))

;;; ---- inodes ----------------------------------------------------------------------------------

(defun %inode-csum (fs ino in)
  (let* ((c (copy-seq in))
         (gen (%u32 in #x64))
         (seed (%crc32c-u32 gen (%crc32c-u32 ino (fs-csum-seed fs)))))
    (%put16 c #x7C 0)
    (when (and (> (length c) 128) (>= (%u16 c #x80) 4)) (%put16 c #x82 0))
    (ext4-crc32c c seed)))

(defun %inode-put (fs ino in)
  "Write inode INO's octets IN, checksummed."
  (when (%metadata-csum-p fs)
    (let ((c (%inode-csum fs ino in)))
      (%put16 in #x7C (logand c #xFFFF))
      (when (and (> (length in) 128) (>= (%u16 in #x80) 4)) (%put16 in #x82 (ash c -16)))))
  (destructuring-bind (blk . off) (%inode-location fs ino)
    (let ((b (%read-block fs blk)))
      (replace b in :start1 off)
      (%write-block fs blk b))))

(defun %inode-seed (fs ino in)
  (%crc32c-u32 (%u32 in #x64) (%crc32c-u32 ino (fs-csum-seed fs))))

(defun %now () (- (get-universal-time) 2208988800))

(defun %set-times (in fields time)
  (dolist (f fields)
    (%put32 in (ecase f (:atime 8) (:ctime #xC) (:mtime #x10)) (ldb (byte 32 0) time))
    (when (and (> (length in) 128) (>= (%u16 in #x80) 24))
      ;; the _extra words: epoch bits 0-1 (for dates past 2038), nanoseconds 0
      (%put32 in (ecase f (:atime #x8C) (:ctime #x84) (:mtime #x88)) (ldb (byte 2 32) time)))))

(defconstant +extents-per-leaf-max+ 4)   ; leaf blocks an inode's root can index

(defun %extent-entries (runs)
  "RUNS ((LOGICAL PHYSICAL LENGTH) ...) cut to extents of at most 32768 blocks."
  (let ((out nil))
    (dolist (r runs (nreverse out))
      (destructuring-bind (lb pb len) r
        (loop while (plusp len)
              do (let ((k (min len 32768)))
                   (push (list lb pb k) out)
                   (incf lb k) (incf pb k) (decf len k)))))))

(defun %put-extent-node (node at entries max depth)
  "An extent header at AT of NODE for ENTRIES (leaf: (LB PB LEN); index: (LB BLOCK))."
  (%put16 node at #xF30A) (%put16 node (+ at 2) (length entries)) (%put16 node (+ at 4) max)
  (%put16 node (+ at 6) depth) (%put32 node (+ at 8) 0)
  (loop for e in entries for o from (+ at 12) by 12
        do (if (zerop depth)
               (destructuring-bind (lb pb len) e
                 (%put32 node o lb) (%put16 node (+ o 4) len)
                 (%put16 node (+ o 6) (ash pb -32)) (%put32 node (+ o 8) (ldb (byte 32 0) pb)))
               (destructuring-bind (lb blk) e
                 (%put32 node o lb) (%put32 node (+ o 4) (ldb (byte 32 0) blk))
                 (%put16 node (+ o 8) (ash blk -32)) (%put16 node (+ o 10) 0)))))

(defun %set-extents (fs ino in runs &optional (goal-group (floor (1- ino) (fs-inodes-per-group fs))))
  "Make IN's i_block the extent tree of RUNS ((LOGICAL PHYSICAL LENGTH) ...): in the
   inode for up to 4 extents, else one level of leaf blocks (allocated here, written
   with their checksums).  Sets the block count; IN's generation must be set.  The
   old tree's blocks are the caller's to free."
  (let* ((bs (fs-block-size fs))
         (entries (%extent-entries runs))
         (per-leaf (floor (- bs 12) 12))
         (leaves nil))
    (fill in 0 :start #x28 :end (+ #x28 60))
    (if (<= (length entries) 4)
        (%put-extent-node in #x28 entries 4 0)
        (let ((nleaves (ceiling (length entries) per-leaf)))
          (when (> nleaves +extents-per-leaf-max+)
            (error "ext4: ~d extents need a deeper tree than this writer makes" (length entries)))
          (setq leaves (loop for r in (%alloc-blocks fs nleaves goal-group)
                             nconc (loop for k from 0 below (cdr r) collect (+ (car r) k))))
          (let ((index nil) (rest entries))
            (dolist (lb leaves)
              (let ((chunk (subseq rest 0 (min per-leaf (length rest))))
                    (node (%octets bs)))
                (setq rest (nthcdr (length chunk) rest))
                (%put-extent-node node 0 chunk per-leaf 0)
                (when (%metadata-csum-p fs)
                  (let ((tail (+ 12 (* 12 per-leaf))))
                    (%put32 node tail (ext4-crc32c node (%inode-seed fs ino in) 0 tail))))
                (%write-block fs lb node)
                (push (list (first (first chunk)) lb) index)))
            (%put-extent-node in #x28 (nreverse index) 4 1))))
    (let ((sectors (* (+ (length leaves) (reduce #'+ entries :key #'third)) (floor bs 512))))
      (%put32 in #x1C (ldb (byte 32 0) sectors)) (%put16 in #x74 (ldb (byte 16 32) sectors)))
    (%put32 in #x20 (logior (logandc2 (%inode-flags in) +flag-inline-data+) +flag-extents+))))

(defun %extent-tree-blocks (fs in)
  "Every block an extent inode holds, as ((START . LENGTH) ...); second value, just its
   tree's own (index and leaf) blocks."
  (let ((acc nil) (tree nil))
    (labels ((walk (node)
               (let ((n (%u16 node 2)) (d (%u16 node 6)))
                 (dotimes (i n)
                   (let ((o (+ 12 (* 12 i))))
                     (if (zerop d)
                         (let ((len (%u16 node (+ o 4))))
                           (push (cons (logior (%u32 node (+ o 8)) (ash (%u16 node (+ o 6)) 32))
                                       (if (> len 32768) (- len 32768) len))
                                 acc))
                         (let ((b (logior (%u32 node (+ o 4)) (ash (%u16 node (+ o 8)) 32))))
                           (push (cons b 1) tree)
                           (walk (%read-block fs b)))))))))
      (walk (subseq in #x28 (+ #x28 60))))
    (values (append tree acc) tree)))

(defun %runs-from-allocation (allocated)
  "((START . LENGTH) ...) from logical block 0 on, as ((LOGICAL PHYSICAL LENGTH) ...)."
  (let ((lb 0))
    (mapcar (lambda (r) (prog1 (list lb (car r) (cdr r)) (incf lb (cdr r)))) allocated)))

(defun %write-data (fs runs octets)
  "OCTETS into the blocks of RUNS, in order, the last block zero-padded."
  (let ((bs (fs-block-size fs)) (pos 0))
    (dolist (r runs)
      (let ((v (%octets (* bs (cdr r)))))
        (replace v octets :start2 (min pos (length octets)) :end2 (min (length octets) (+ pos (length v))))
        (%dev-write fs (* (car r) bs) v)
        (incf pos (length v))))))

;;; ---- directories -------------------------------------------------------------------------------

(defun %dir-tail-p (fs blk)
  "Does directory block BLK end in a checksum tail?"
  (let ((o (- (fs-block-size fs) 12)))
    (and (%metadata-csum-p fs)
         (zerop (%u32 blk o)) (= (%u16 blk (+ o 4)) 12) (zerop (aref blk (+ o 6))) (= (aref blk (+ o 7)) #xDE))))

(defun %dir-block-put (fs dir-ino dir-in pb blk)
  (when (%dir-tail-p fs blk)
    (let ((o (- (fs-block-size fs) 12)))
      (%put32 blk (+ o 8) (ext4-crc32c blk (%inode-seed fs dir-ino dir-in) 0 o))))
  (%write-block fs pb blk))

(defun %rec-len-needed (name-len) (* 4 (ceiling (+ 8 name-len) 4)))

(defun %dir-insert-in-block (fs blk name-octets ino file-type)
  "Put the entry in directory block BLK if it has room: BLK changed, or NIL."
  (let* ((need (%rec-len-needed (length name-octets)))
         (end (if (%dir-tail-p fs blk) (- (fs-block-size fs) 12) (fs-block-size fs)))
         (o 0))
    (loop while (< o end)
          do (let* ((eino (%u32 blk o)) (rec (%u16 blk (+ o 4))) (nl (aref blk (+ o 6)))
                    (used (if (zerop eino) 0 (%rec-len-needed nl))))
               (when (< rec 8) (return nil))
               (when (>= (- rec used) need)
                 (let ((at (+ o used)))
                   (when (plusp used) (%put16 blk (+ o 4) used))
                   (fill blk 0 :start at :end (+ o rec))
                   (%put32 blk at ino) (%put16 blk (+ at 4) (- rec used))
                   (setf (aref blk (+ at 6)) (length name-octets) (aref blk (+ at 7)) file-type)
                   (replace blk name-octets :start1 (+ at 8))
                   (return-from %dir-insert-in-block blk)))
               (incf o rec)))
    nil))

(defun %empty-dir-block (fs)
  (let* ((bs (fs-block-size fs)) (blk (%octets bs)) (tail (%metadata-csum-p fs)))
    (%put16 blk 4 (if tail (- bs 12) bs))
    (when tail (%put16 blk (+ (- bs 12) 4) 12) (setf (aref blk (+ (- bs 12) 7)) #xDE))
    blk))

(defun %logical->physical (runs lb)
  (dolist (r runs nil)
    (destructuring-bind (l p len u) r
      (declare (ignore u))
      (when (and (<= l lb) (< lb (+ l len))) (return (+ p (- lb l)))))))

;;; half-MD4, the htree name hash (fs/ext4/hash.c)

(defun %u32+ (&rest xs) (ldb (byte 32 0) (apply #'+ xs)))
(defun %rol32 (x s) (ldb (byte 32 0) (logior (ash x s) (ash x (- s 32)))))

(defun %half-md4 (buf in)
  (let ((a (aref buf 0)) (b (aref buf 1)) (c (aref buf 2)) (d (aref buf 3))
        (k2 #o13240474631) (k3 #o15666365641))
    (flet ((f (x y z) (logxor z (logand x (logxor y z))))
           (g (x y z) (%u32+ (logand x y) (logand (logxor x y) z)))
           (h (x y z) (logxor x y z)))
      (macrolet ((r (fn a b c d i k s)
                   `(setq ,a (%rol32 (%u32+ ,a (,fn ,b ,c ,d) (aref in ,i) ,k) ,s))))
        (r f a b c d 0 0 3) (r f d a b c 1 0 7) (r f c d a b 2 0 11) (r f b c d a 3 0 19)
        (r f a b c d 4 0 3) (r f d a b c 5 0 7) (r f c d a b 6 0 11) (r f b c d a 7 0 19)
        (r g a b c d 1 k2 3) (r g d a b c 3 k2 5) (r g c d a b 5 k2 9) (r g b c d a 7 k2 13)
        (r g a b c d 0 k2 3) (r g d a b c 2 k2 5) (r g c d a b 4 k2 9) (r g b c d a 6 k2 13)
        (r h a b c d 3 k3 3) (r h d a b c 7 k3 9) (r h c d a b 2 k3 11) (r h b c d a 6 k3 15)
        (r h a b c d 1 k3 3) (r h d a b c 5 k3 9) (r h c d a b 0 k3 11) (r h b c d a 4 k3 15)))
    (setf (aref buf 0) (%u32+ (aref buf 0) a) (aref buf 1) (%u32+ (aref buf 1) b)
          (aref buf 2) (%u32+ (aref buf 2) c) (aref buf 3) (%u32+ (aref buf 3) d))))

(defun %str2hashbuf (msg start len num signed)
  (let* ((pad (let ((p (logior len (ash len 8)))) (ldb (byte 32 0) (logior p (ash p 16)))))
         (val pad) (out (make-array num :initial-element pad)) (k 0))
    (when (> len (* num 4)) (setq len (* num 4)))
    (dotimes (i len)
      (let ((ch (aref msg (+ start i))))
        (when (and signed (>= ch 128)) (setq ch (- ch 256)))
        (setq val (ldb (byte 32 0) (+ ch (ash val 8)))))
      (when (= (mod i 4) 3) (setf (aref out k) val) (incf k) (setq val pad)))
    (when (< k num) (setf (aref out k) val))
    out))

(defun %dx-hash (fs name-octets version)
  "The htree hash of NAME-OCTETS for VERSION (1 or 4: half-MD4, signed or unsigned)."
  (unless (member version '(1 4)) (error "ext4: htree hash version ~d is not supported (half-MD4 only)" version))
  (let* ((sb (fs-sb fs))
         (seed (loop for i from 0 below 4 collect (%u32 sb (+ #xEC (* 4 i)))))
         (buf (make-array 4 :initial-contents
                          (if (some #'plusp seed) seed '(#x67452301 #xEFCDAB89 #x98BADCFE #x10325476))))
         (len (length name-octets)) (p 0))
    (loop while (> len 0)
          do (%half-md4 buf (%str2hashbuf name-octets p len 8 (= version 1)))
             (decf len 32) (incf p 32))
    (let ((h (logandc2 (aref buf 1) 1)))
      (if (= h (ash #x7FFFFFFF 1)) (ash (1- #x7FFFFFFF) 1) h))))

(defun %dx-leaf (fs runs name-octets)
  "The logical block of the htree leaf NAME-OCTETS belongs in."
  (let* ((root (%read-block fs (%logical->physical runs 0)))
         (version (aref root #x1C))
         (version (if (and (<= version 2) (logtest (%u32 (fs-sb fs) #x160) #x2)) (+ version 3) version))
         (hash (%dx-hash fs name-octets version))
         (levels (aref root #x1E)))
    (labels ((pick (node at)
               ;; entries at AT: count at AT+2, entry i>0 = (hash, block) at AT+8i
               (let ((count (%u16 node (+ at 2))) (blk (%u32 node (+ at 4))))
                 (loop for i from 1 below count
                       do (if (<= (%u32 node (+ at (* 8 i))) hash)
                              (setq blk (%u32 node (+ at (* 8 i) 4)))
                              (return)))
                 blk)))
      (let ((b (pick root (+ #x18 (aref root #x1D)))))
        (dotimes (l levels b)
          (setq b (pick (%read-block fs (%logical->physical runs b)) 8)))))))

(defun %dir-check (fs dir-ino name)
  "Signal now, before anything is allocated, if NAME cannot go into DIR-INO."
  (let* ((dir-in (%inode fs dir-ino)) (octets (%utf8-octets name)))
    (when (or (zerop (length octets)) (> (length octets) 255) (find (char-code #\/) octets))
      (error "ext4: ~s is not a usable name" name))
    (when (logtest (%inode-flags dir-in) +flag-inline-data+)
      (error "ext4: directories with inline data are not writable here"))
    (unless (logtest (%inode-flags dir-in) +flag-extents+)
      (error "ext4: directories with block maps are not writable here"))
    (when (logtest (%inode-flags dir-in) +flag-index+)
      (let* ((runs (%inode-runs fs dir-in))
             (pb (%logical->physical runs (%dx-leaf fs runs octets))))
        (unless (%dir-insert-in-block fs (%read-block fs pb) octets 1 1)
          (error "ext4: the htree leaf for ~s is full (splitting is not supported)" name))))))

(defun %dir-add (fs dir-ino name ino file-type time)
  "Add NAME -> INO to directory DIR-INO (growing a linear one by a block when it is
   full), and set its change times to TIME."
  (let* ((dir-in (%inode fs dir-ino))
         (octets (%utf8-octets name))
         (bs (fs-block-size fs))
         (ft (if (logtest (fs-incompat fs) +incompat-filetype+) file-type 0)))
    (when (> (length octets) 255) (error "ext4: the name ~s is too long" name))
    (when (logtest (%inode-flags dir-in) +flag-inline-data+)
      (error "ext4: directories with inline data are not writable here"))
    (unless (logtest (%inode-flags dir-in) +flag-extents+)
      (error "ext4: directories with block maps are not writable here"))
    (let* ((runs (%inode-runs fs dir-in))
           (nblocks (ceiling (%inode-size fs dir-in) bs)))
      (if (logtest (%inode-flags dir-in) +flag-index+)
          (let* ((lb (%dx-leaf fs runs octets)) (pb (%logical->physical runs lb))
                 (blk (%dir-insert-in-block fs (%read-block fs pb) octets ino ft)))
            (unless blk (error "ext4: the htree leaf for ~s is full (splitting is not supported)" name))
            (%dir-block-put fs dir-ino dir-in pb blk))
          (unless (dotimes (lb nblocks nil)
                    (let* ((pb (%logical->physical runs lb))
                           (blk (and pb (%dir-insert-in-block fs (%read-block fs pb) octets ino ft))))
                      (when blk (%dir-block-put fs dir-ino dir-in pb blk) (return t))))
            ;; full: a new block at the end
            (let* ((new (first (%alloc-blocks fs 1 (floor (1- dir-ino) (fs-inodes-per-group fs)))))
                   (blk (%dir-insert-in-block fs (%empty-dir-block fs) octets ino ft))
                   (old (mapcar (lambda (r) (list (first r) (second r) (third r)))
                                (remove-if #'fourth runs)))
                   (last (car (last old))))
              (%dir-block-put fs dir-ino dir-in (car new) blk)
              (if (and last (= (+ (first last) (third last)) nblocks)
                       (= (+ (second last) (third last)) (car new)))
                  (incf (third last))
                  (setq old (append old (list (list nblocks (car new) 1)))))
              (let ((tree (nth-value 1 (%extent-tree-blocks fs dir-in))))
                (%set-extents fs dir-ino dir-in old)
                (when tree (%mark-blocks fs tree nil)))
              (%put32 dir-in 4 (* bs (1+ nblocks)))))))
    (%set-times dir-in '(:ctime :mtime) time)
    (%inode-put fs dir-ino dir-in)))

;;; ---- files -------------------------------------------------------------------------------------

(defun %split-parent (path)
  (let ((parts (%split-path path)))
    (unless parts (error "ext4: ~s names no file" path))
    (values (format nil "/~{~a~^/~}" (butlast parts)) (car (last parts)))))

(defun ext4-write-file (fs path octets &key (mode #o644) (uid 0) (gid 0) mtime)
  "Make the regular file at PATH hold OCTETS: a new file in an existing directory, or
   new contents for the one there (its blocks freed, new ones written).  The inode
   number."
  (%check-writable fs)
  (unless (logtest (fs-incompat fs) +incompat-extents+)
    (error "ext4: writing needs the extents feature (ext2 and ext3 are read-only here)"))
  (let* ((octets (coerce octets '(simple-array (unsigned-byte 8) (*))))
         (bs (fs-block-size fs))
         (time (or mtime (%now))))
    (multiple-value-bind (dir name) (%split-parent path)
      (let* ((dir-ino (or (ext4-lookup fs dir) (error "ext4: no directory ~s" dir)))
             (dir-in (%inode fs dir-ino))
             (existing (progn (unless (eq (%inode-type dir-in) :directory) (error "ext4: ~s is not a directory" dir))
                              (find name (%directory-entries fs dir-ino) :key #'first :test #'string=)))
             (group (floor (1- dir-ino) (fs-inodes-per-group fs))))
        (when (and existing (not (eq (%inode-type (%inode fs (third existing))) :file)))
          (error "ext4: ~s exists and is not a regular file" path))
        (unless existing (%dir-check fs dir-ino name))
        (let* ((ino (if existing (third existing) nil))
               (old (and ino (%inode fs ino))))
          ;; the old blocks go first, so the new contents can reuse them
          (let ((freed (and old (cond ((logtest (%inode-flags old) +flag-inline-data+) nil)
                                      ((logtest (%inode-flags old) +flag-extents+) (%extent-tree-blocks fs old))
                                      (t (error "ext4: ~s has a block map; only extent files can be rewritten" path))))))
            (when freed (%mark-blocks fs freed nil))
          (let* ((runs (handler-case
                           (%alloc-blocks fs (ceiling (length octets) bs)
                                          (if ino (floor (1- ino) (fs-inodes-per-group fs)) group))
                         (error (e) (when freed (%mark-blocks fs freed t)) (error e)))))
            (%write-data fs runs octets)
            (%dev-flush fs)
            (unless ino (setq ino (%alloc-inode fs group nil)))
            (let ((in (or old (%octets (fs-inode-size fs)))))
              (unless old
                (%put16 in 0 (logior #x8000 (logand mode #o7777)))
                (%put16 in 2 (ldb (byte 16 0) uid)) (%put16 in #x78 (ldb (byte 16 16) uid))
                (%put16 in #x18 (ldb (byte 16 0) gid)) (%put16 in #x7A (ldb (byte 16 16) gid))
                (%put16 in #x1A 1)
                (%put32 in #x64 (random #x100000000))
                (when (> (fs-inode-size fs) 128)
                  (%put16 in #x80 (min 32 (- (fs-inode-size fs) 128)))
                  (when (>= (%u16 in #x80) 28) (%put32 in #x90 (ldb (byte 32 0) time))))
                (%set-times in '(:atime) time))
              (%set-times in '(:ctime :mtime) time)
              (%put32 in 4 (ldb (byte 32 0) (length octets))) (%put32 in #x6C (ash (length octets) -32))
              (%set-extents fs ino in (%runs-from-allocation runs))
              (%inode-put fs ino in))
            (%dev-flush fs)
            (unless existing (%dir-add fs dir-ino name ino 1 time))
            (%sb-write fs)
            (%dev-flush fs)
            ino)))))))
