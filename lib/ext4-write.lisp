;;;; lib/ext4-write.lisp -- writing ext4: files, directories, names, and the journal.
;;;;
;;;;   (ext4-write-file fs path octets &key mode uid gid mtime)  create or replace a file
;;;;   (ext4-write-range fs path pos octets)    bytes into a file at POS (made, grown as needed)
;;;;   (ext4-truncate fs path size)             cut or extend (sparsely) a file
;;;;   (ext4-mkdir fs path &key mode)           a directory (and none of its parents)
;;;;   (ext4-delete fs path)                    a file, symlink or empty directory
;;;;   (ext4-rename fs from to)                 rename(2): TO replaced, across directories
;;;;   (ext4-symlink fs path target)            a symbolic link
;;;;   (ext4-link fs existing new)              a hard link to a file
;;;;   (ext4-replay-journal fs)                 recover a journal left full (see below)
;;;;   (ext4-sync fs)                           a write barrier (each operation is one already)
;;;;
;;;; Every operation is ONE TRANSACTION.  Its metadata blocks are gathered in memory as it
;;;; runs (reads see them); an error throws them away, leaving the disk as it was.  Then,
;;;; on a filesystem with a journal, as ext4 does in its ordered mode:
;;;;   1. the file data it wrote goes to the device, and a flush;
;;;;   2. RECOVER is set in the superblock, the metadata goes into the journal as a jbd2
;;;;      transaction (descriptor blocks, the blocks, with v2/v3 checksums where the journal
;;;;      has that feature), a flush, the commit block, a flush -- the commit point;
;;;;   3. the blocks are written home (checkpoint), a flush;
;;;;   4. the journal is marked empty, RECOVER cleared, a flush.
;;;; A machine that stops anywhere in that comes back -- through the kernel's replay,
;;;; e2fsck's, or EXT4-REPLAY-JOURNAL's -- with the operation done entirely or not at all.
;;;; Blocks an operation frees are not reused by it, so new data never lands on blocks the
;;;; old state still names.  Data written over a file's existing blocks (WRITE-RANGE inside
;;;; the file) is not journalled, as in ordered mode.  Without a journal (ext4 made with
;;;; ^has_journal) the blocks are written in place, data first, without that guarantee.
;;;;
;;;; Kept right: block and inode bitmaps, descriptors' and superblock's counts, link counts,
;;;; and every checksum metadata_csum (or gdt_csum) asks for.  Files are written as extents
;;;; (in the inode, or one level of leaf blocks: 1360 extents at 4 KB).  Names go into the
;;;; first linear directory block with room, a new block when none has, or the htree leaf
;;;; their hash picks, split when full.  Refused before anything is touched: writing on ext2
;;;; or ext3 (no extents), directories with inline data, block-mapped files' contents.

(in-package #:fs-ext4)

;;; ---- the device ------------------------------------------------------------------------

(defun %dev-write (fs off octets)
  (let ((w (ext4-device-write (fs-dev fs))))
    (unless w (error "ext4: the device is read-only (no :write function)"))
    (funcall w off octets)))

(defun %dev-flush (fs)
  (let ((f (ext4-device-flush (fs-dev fs)))) (when f (funcall f))))

(defun %home-write (fs b octets)
  "Block B to the device now (bypassing any transaction), and the cache."
  (%dev-write fs (* b (fs-block-size fs)) octets)
  (setf (gethash b (fs-cache fs)) (copy-seq octets)))

(defun %write-block (fs b octets)
  "Metadata block B: into the running transaction, or to the device when there is none."
  (if (fs-tx fs)
      (setf (gethash b (fs-tx fs)) (copy-seq octets))
      (%home-write fs b octets)))

(defun %write-data-blocks (fs start octets)
  "File data: whole blocks from block START, to the device at once (ordered mode)."
  (let ((bs (fs-block-size fs)))
    (%dev-write fs (* start bs) octets)
    (loop for k from 0 below (floor (length octets) bs) do (remhash (+ start k) (fs-cache fs)))))

(defun %check-writable (fs)
  (case (fs-journal fs)
    (:needs-recovery (error "ext4: the journal needs recovery; EXT4-REPLAY-JOURNAL first"))
    (:in-use (error "ext4: the filesystem is mounted (its journal is in use)")))
  (unless (ext4-device-write (fs-dev fs)) (error "ext4: the device is read-only (no :write function)"))
  (unless (logtest (fs-incompat fs) +incompat-extents+)
    (error "ext4: writing needs the extents feature (ext2 and ext3 are read-only here)")))

(defun %metadata-csum-p (fs) (logtest (fs-ro-compat fs) +ro-compat-metadata-csum+))

;;; ---- the superblock ----------------------------------------------------------------------

(defun %sb-octets (fs sb)
  "SB checksummed, as the primary copy is written."
  (let ((c (copy-seq sb)))
    (when (%metadata-csum-p fs) (%put32 c #x3FC (ext4-crc32c c #xFFFFFFFF 0 #x3FC)))
    c))

(defun %sb-block (fs) (floor 1024 (fs-block-size fs)))

(defun %sb-in-block (fs sb)
  "The block holding the primary superblock, with SB in it."
  (let ((b (%read-block fs (%sb-block fs))) (off (- 1024 (* (%sb-block fs) (fs-block-size fs)))))
    (replace b (%sb-octets fs sb) :start1 off)
    b))

(defun %sb-write (fs)
  "FS's superblock (the primary copy), through the transaction."
  (%write-block fs (%sb-block fs) (%sb-in-block fs (fs-sb fs))))

(defun %sb-free-blocks (fs)
  (logior (%u32 (fs-sb fs) #x0C)
          (if (logtest (fs-incompat fs) +incompat-64bit+) (ash (%u32 (fs-sb fs) #x158) 32) 0)))

(defun %sb-add-free (fs dblocks dinodes)
  (let ((sb (fs-sb fs)) (fb (+ (%sb-free-blocks fs) dblocks)))
    (%put32 sb #x0C (ldb (byte 32 0) fb))
    (when (logtest (fs-incompat fs) +incompat-64bit+) (%put32 sb #x158 (ash fb -32)))
    (%put32 sb #x10 (+ (%u32 sb #x10) dinodes))))

;;; ---- the journal's shape -------------------------------------------------------------------

(defun %journal-geometry (fs)
  "NIL without an internal journal, else a plist: :map (journal block -> fs block), :jsb
   (octets), :jsb-block, :first, :maxlen, :incompat, :v3, :v2, :b64."
  (let ((jino (%u32 (fs-sb fs) 224)))
    (when (and (logtest (fs-compat fs) +compat-has-journal+) (plusp jino)
               (not (logtest (fs-incompat fs) +incompat-journal-dev+)))
      (let* ((runs (%inode-runs fs (%inode fs jino)))
             (map (lambda (jb)
                    (dolist (r runs (error "ext4: journal block ~d is not mapped" jb))
                      (destructuring-bind (lb pb len u) r
                        (declare (ignore u))
                        (when (and (<= lb jb) (< jb (+ lb len))) (return (+ pb (- jb lb))))))))
             (jsb-block (funcall map 0))
             (jsb (%dev-read fs (* jsb-block (fs-block-size fs)) (fs-block-size fs)))
             (v2p (>= (%be32 jsb 4) 4))
             (incompat (if v2p (%be32 jsb #x28) 0)))
        (unless (= (%be32 jsb 0) +jbd2-magic+) (error "ext4: the journal has no jbd2 superblock"))
        (list :map map :jsb jsb :jsb-block jsb-block :first (%be32 jsb #x14) :maxlen (%be32 jsb #x10)
              :incompat incompat
              :v3 (logtest incompat +jbd2-feature-csum-v3+) :v2 (logtest incompat +jbd2-feature-csum-v2+)
              :b64 (logtest incompat +jbd2-feature-64bit+)
              :compat-csum (and v2p (logtest (%be32 jsb #x24) 1)))))))

(defun %jsb-write (fs geo start sequence)
  (let ((jsb (copy-seq (getf geo :jsb))))
    (%putbe32 jsb #x1C start)
    (%putbe32 jsb #x18 (ldb (byte 32 0) sequence))
    (when (or (getf geo :v2) (getf geo :v3))
      (%putbe32 jsb #xFC 0)
      (%putbe32 jsb #xFC (ext4-crc32c jsb #xFFFFFFFF 0 1024)))
    (%dev-write fs (* (getf geo :jsb-block) (fs-block-size fs)) jsb)
    (setf (getf geo :jsb) jsb)))

(defun ext4-replay-journal (fs)
  "Write the journal's committed blocks to the device, then mark the journal empty and
   clear the superblock's RECOVER flag.  The number of blocks written (0 when there was
   nothing to replay)."
  (case (fs-journal fs)
    (:in-use (error "ext4: the filesystem is mounted (its journal is in use)"))
    (:needs-recovery nil)
    (t (return-from ext4-replay-journal 0)))
  (unless (ext4-device-write (fs-dev fs)) (error "ext4: the device is read-only (no :write function)"))
  (let* ((overlay (fs-overlay fs)) (n 0)
         (info (fs-journal-info fs))
         (geo (%journal-geometry fs)))
    ;; 1. the blocks, in block order
    (let ((blocks nil))
      (maphash (lambda (b v) (declare (ignore v)) (push b blocks)) overlay)
      (dolist (b (sort blocks #'<))
        (%home-write fs b (gethash b overlay))
        (incf n)))
    (%dev-flush fs)
    ;; 2. the journal: empty, the next transaction's sequence
    (%jsb-write fs geo 0 (1+ (getf info :next-sequence)))
    (%dev-flush fs)
    ;; 3. the superblock (the journal's copy of it, where it had one, is FS-SB now)
    (setf (fs-overlay fs) nil (fs-journal fs) :clean)
    (setf (fs-incompat fs) (logandc2 (fs-incompat fs) +incompat-recover+))
    (%put32 (fs-sb fs) 96 (fs-incompat fs))
    (%home-write fs (%sb-block fs) (%sb-in-block fs (fs-sb fs)))
    (%dev-flush fs)
    (clrhash (fs-gd-cache fs))
    n))

;;; ---- transactions ------------------------------------------------------------------------

(defun %run-tx (fs fn)
  "FN as one transaction (or as part of the running one)."
  (if (fs-tx fs)
      (funcall fn)
      (let ((sb (copy-seq (fs-sb fs)))
            (shape (list (fs-block-count fs) (fs-groups fs) (fs-inode-count fs)))
            (done nil))
        (setf (fs-tx fs) (make-hash-table) (fs-tx-freed fs) (make-hash-table)
              (fs-tx-freed-groups fs) (make-hash-table))
        (unwind-protect
             (multiple-value-prog1 (funcall fn)
               (%commit fs)
               (setq done t))
          (unless done
            ;; thrown away: nothing of it reached the disk's metadata
            (setf (fs-sb fs) sb)
            (destructuring-bind (b g i) shape
              (setf (fs-block-count fs) b (fs-groups fs) g (fs-inode-count fs) i))
            (clrhash (fs-alloc-hints fs)))      ; the bitmaps it set are not set after all
          (setf (fs-tx fs) nil (fs-tx-freed fs) nil (fs-tx-freed-groups fs) nil)
          (clrhash (fs-gd-cache fs))))))

(defmacro %with-tx ((fs) &body body) `(%run-tx ,fs (lambda () ,@body)))

(defun ext4-sync (fs)
  "A write barrier: everything written so far is durable before anything after it.
   (Each operation already ends with one.)"
  (%dev-flush fs) t)

(defvar *tx-geometry* nil
  "When set, the journal a commit goes through (as %journal-geometry gives it), rather than
   the one the transaction's own inode 8 describes: moving the journal commits in the old.")
(defvar *checkpoint-last* nil
  "A block a commit's checkpoint writes after all the others, behind a flush of its own.")

(defun %commit (fs)
  ;; the superblock's counts, as the operation left them, go with its blocks
  (when (plusp (hash-table-count (fs-tx fs))) (%sb-write fs))
  (let* ((tx (fs-tx fs))
         (blocks (let ((l nil)) (maphash (lambda (b v) (declare (ignore v)) (push b l)) tx) (sort l #'<)))
         (geo (and blocks (or *tx-geometry* (%journal-geometry fs)))))
    (when blocks
      (%dev-flush fs)                           ; 1. the data first
      (when (and geo (getf geo :compat-csum) (not (getf geo :v2)) (not (getf geo :v3)))
        (setq geo nil))                         ; a v1-checksum journal: written in place instead
      (if (null geo)
          (progn
            (dolist (b blocks) (%home-write fs b (gethash b tx)))
            (%dev-flush fs))
          (%commit-journalled fs geo tx blocks)))))

(defun %tag-bytes (geo) (cond ((getf geo :v3) 16) ((getf geo :b64) 12) (t 8)))

(defun %commit-journalled (fs geo tx blocks)
  (let* ((bs (fs-block-size fs))
         (jsb (getf geo :jsb))
         (seq (%be32 jsb #x18))
         (first (getf geo :first)) (maxlen (getf geo :maxlen)) (map (getf geo :map))
         (csum (or (getf geo :v2) (getf geo :v3)))
         (jseed (ext4-crc32c jsb #xFFFFFFFF #x30 #x40))
         (tagb (%tag-bytes geo))
         (room (- bs (if csum 4 0)))      ; tags end before the descriptor's checksum tail
         (sbb (%sb-block fs))
         (pos first))
    (unless (= (%be32 jsb #x1C) 0) (error "ext4: the journal is not empty"))
    ;; the superblock goes in with RECOVER set, so a checkpoint cut short still says so
    (let ((sb (copy-seq (fs-sb fs))))
      (%put32 sb 96 (logior (%u32 sb 96) +incompat-recover+))
      (setf (gethash sbb tx) (let ((b (or (gethash sbb tx) (%read-block fs sbb))))
                               (replace b (%sb-octets fs sb) :start1 (- 1024 (* sbb bs)))
                               b))
      (unless (member sbb blocks) (setq blocks (sort (cons sbb blocks) #'<)))
      ;; 2a. RECOVER on the device's superblock, before the journal holds anything
      (let ((raw (%dev-read fs (* sbb bs) bs)) (off (- 1024 (* sbb bs))))
        (unless (logtest (%u32 raw (+ off 96)) +incompat-recover+)
          (let ((s (subseq raw off (+ off 1024))))
            (%put32 s 96 (logior (%u32 s 96) +incompat-recover+))
            (replace raw (%sb-octets fs s) :start1 off)
            (%dev-write fs (* sbb bs) raw)
            (%dev-flush fs)))))
    (labels ((jwrite (octets) (%dev-write fs (* (funcall map pos) bs) octets) (setq pos (1+ pos)))
             (header (type) (let ((h (%octets bs))) (%putbe32 h 0 +jbd2-magic+) (%putbe32 h 4 type) (%putbe32 h 8 seq) h)))
      ;; how many blocks: descriptors (each holding as many tags as fit), the blocks, the commit
      (let* ((per (max 1 (floor (- room 16) tagb)))
             (need (+ (ceiling (length blocks) (max 1 (1- per))) (length blocks) 1)))
        (when (> need (- maxlen first)) (error "ext4: ~d blocks do not fit the journal (~d)" need (- maxlen first))))
      ;; 2b. descriptors and blocks
      (let ((rest blocks))
        (loop while rest
              do (let ((desc (header 1)) (o 12) (batch nil) (first-tag t))
                   (loop while (and rest (<= (+ o tagb (if first-tag 16 0)) room))
                         do (let* ((b (pop rest)) (data (copy-seq (gethash b tx))) (flags 0))
                              (when (= (%be32 data 0) +jbd2-magic+) (%putbe32 data 0 0) (setq flags (logior flags 1)))
                              (unless first-tag (setq flags (logior flags 2)))
                              ;; the last tag of this descriptor: nothing left, or no room for another
                              (when (or (null rest) (> (+ o tagb (if first-tag 16 0) tagb) room))
                                (setq flags (logior flags 8)))
                              (let ((c (and csum (ext4-crc32c data (%crc32c-be32 seq jseed)))))
                                (%putbe32 desc o (ldb (byte 32 0) b))
                                (cond ((getf geo :v3)
                                       (%putbe32 desc (+ o 4) flags) (%putbe32 desc (+ o 8) (ash b -32))
                                       (%putbe32 desc (+ o 12) (or c 0)))
                                      (t
                                       (setf (aref desc (+ o 4)) (ldb (byte 8 8) (or c 0)) (aref desc (+ o 5)) (ldb (byte 8 0) (or c 0))
                                             (aref desc (+ o 6)) (ldb (byte 8 8) flags) (aref desc (+ o 7)) (ldb (byte 8 0) flags))
                                       (when (getf geo :b64) (%putbe32 desc (+ o 8) (ash b -32))))))
                              (incf o tagb)
                              (when first-tag (replace desc jsb :start1 o :start2 #x30 :end2 #x40) (incf o 16))
                              (setq first-tag nil)
                              (push data batch)
                              (when (logtest flags 8) (return))))
                   (when csum (%putbe32 desc (- bs 4) (ext4-crc32c desc jseed 0 bs)))
                   (jwrite desc)
                   (dolist (d (nreverse batch)) (jwrite d)))))
      (%jsb-write fs geo first seq)
      (%dev-flush fs)
      ;; 2c. the commit block: the commit point
      (let ((c (header 2)) (now (%now)))
        (setf (aref c 12) 0 (aref c 13) 0)
        (%putbe32 c 48 (ash now -32)) (%putbe32 c 52 (ldb (byte 32 0) now))
        (when csum (%putbe32 c 16 (ext4-crc32c c jseed 0 bs)))
        (jwrite c))
      (%dev-flush fs)
      ;; 3. checkpoint
      (dolist (b blocks) (unless (eql b *checkpoint-last*) (%home-write fs b (gethash b tx))))
      (%dev-flush fs)
      (when (member *checkpoint-last* blocks)
        (%home-write fs *checkpoint-last* (gethash *checkpoint-last* tx))
        (%dev-flush fs))
      ;; 4. the journal empty again, RECOVER off
      (%jsb-write fs geo 0 (1+ seq))
      (%dev-flush fs)
      (%home-write fs sbb (let ((b (gethash sbb tx)))
                            (replace b (%sb-octets fs (fs-sb fs)) :start1 (- 1024 (* sbb bs)))
                            b))
      (%dev-flush fs))))

(defun %crc32c-be32 (x crc)
  (let ((v (%octets 4))) (%putbe32 v 0 x) (ext4-crc32c v crc)))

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

(defun %block-taken-p (fs bm base i)
  "Is block BASE+I in use -- by the bitmap BM, or freed by the running transaction?"
  (or (%bit bm i) (and (fs-tx-freed fs) (gethash (+ base i) (fs-tx-freed fs)))))

;;; Allocation hints, per group: (FIRST-FREE . LONGEST): every block before FIRST-FREE is
;;; taken, and when LONGEST is not NIL no free run is longer.  Setting bits keeps both true;
;;; freeing lowers FIRST-FREE and forgets LONGEST (%mark-blocks); an aborted transaction
;;; forgets them all.  Without them every allocation rescanned each group from its start.

(defun %hint-freed (fs g i)
  (let ((h (gethash g (fs-alloc-hints fs))))
    (when h (setf (gethash g (fs-alloc-hints fs)) (cons (min (car h) i) nil)))))

(defun %free-runs-in-group (fs g bm want)
  "Free runs (START . LENGTH) of group G's bitmap BM, as absolute blocks; stops once a run
   of WANT is found (returning just that one)."
  (let* ((n (%group-block-count fs g)) (base (%group-first-block fs g)) (runs nil)
         (hint (gethash g (fs-alloc-hints fs)))
         (i (if hint (min (car hint) n) 0))
         (freed (and (fs-tx-freed-groups fs) (gethash g (fs-tx-freed-groups fs))))
         ;; the hint's FIRST-FREE counts blocks this transaction freed as free (they are, once
         ;; it commits), and a group with such blocks gets no LONGEST
         (first-clear nil) (longest 0))
    (flet ((taken (i)
             (cond ((%bit bm i) t)
                   (t (unless first-clear (setq first-clear i))
                      (and freed (gethash (+ base i) (fs-tx-freed fs)) t)))))
      (loop while (< i n)
            do (cond ((and (zerop (logand i 7)) (<= (+ i 8) n) (= (aref bm (ash i -3)) #xFF))
                      (incf i 8))
                     ((taken i) (incf i))
                     (t
                      (let ((s i))
                        (loop while (and (< i n) (not (taken i)) (< (- i s) (min want 32768))) do (incf i))
                        (setq longest (max longest (- i s)))
                        (when (>= (- i s) want)
                          (setf (gethash g (fs-alloc-hints fs)) (cons first-clear (and (not freed) hint (cdr hint))))
                          (return-from %free-runs-in-group (list (cons (+ base s) want))))
                        (push (cons (+ base s) (- i s)) runs))))))
    ;; scanned to the end: the first free block, and (nothing freed here) the longest run
    (setf (gethash g (fs-alloc-hints fs)) (cons (or first-clear n) (and (not freed) longest)))
    runs))

(defun %group-may-hold (fs g n)
  "Can group G hold a run of N, as far as its hint knows?"
  (let ((h (gethash g (fs-alloc-hints fs))))
    (not (and h (cdr h) (< (cdr h) n)))))

(defvar *alloc-groups* nil
  "While a shrink moves things: how many groups (from 0) allocation may use.")

(defun %usable-groups (fs) (if *alloc-groups* (min *alloc-groups* (fs-groups fs)) (fs-groups fs)))

(defun %alloc-blocks (fs n goal-group)
  "Allocate N blocks, as few runs as can be: ((START . LENGTH) ...), in block order.
   Marks them used in the bitmaps, descriptors and superblock."
  (when (zerop n) (return-from %alloc-blocks nil))
  (let ((groups (let ((ng (%usable-groups fs)))
                  (loop for k from 0 below ng collect (mod (+ (min goal-group (1- ng)) k) ng))))
        (chosen nil) (left n))
    ;; first a group with one run that holds them all; else the biggest runs anywhere
    (flet ((usable (g) (not (and (%uninit-bg-p fs) (logtest (%gd-flags fs g) +bg-block-uninit+)
                                 (logtest (fs-incompat fs) +incompat-meta-bg+))))
           (bitmap (g) (%block-bitmap fs g)))
      (dolist (g groups)
        (when (and (usable g) (>= (%gd-free-blocks fs (%gd fs g)) n) (%group-may-hold fs g n))
          (let ((r (%free-runs-in-group fs g (bitmap g) n)))
            (when (and r (= (cdr (first r)) n)) (setq chosen (list (first r)) left 0) (return)))))
      (when (plusp left)
        ;; the runs of the groups from the goal on, until they could hold N twice over:
        ;; the biggest of those
        (let ((all nil) (found 0))
          (dolist (g groups)
            (when (>= found (* 2 n)) (return))
            (when (and (usable g) (plusp (%gd-free-blocks fs (%gd fs g))))
              (let ((r (%free-runs-in-group fs g (bitmap g) (1+ (fs-blocks-per-group fs)))))
                (incf found (reduce #'+ r :key #'cdr))
                (setq all (append r all)))))
          (setq all (sort all #'> :key #'cdr))
          (loop while (and (plusp left) all)
                do (let ((r (pop all)))
                     (push (cons (car r) (min left (cdr r))) chosen)
                     (decf left (min left (cdr r)))))
          (when (plusp left) (error "ext4: no room for ~d blocks" n)))))
    (%mark-blocks fs chosen t)
    (sort chosen #'< :key #'car)))

;;; A group mke2fs left BLOCK_UNINIT has no bitmap written: its bitmap is what the
;;; kernel's ext4_init_block_bitmap makes -- the superblock copy and descriptor table
;;; (with the blocks reserved to grow it) where the group has them, the group's own
;;; bitmaps and inode table where they lie inside it, and the bits past the end.  The
;;; group's first write stores it and clears the flag.

(defun %block-uninit-p (fs g) (and (%uninit-bg-p fs) (logtest (%gd-flags fs g) +bg-block-uninit+)))

(defun %block-bitmap (fs g)
  (if (not (%block-uninit-p fs g))
      (%read-block fs (%gd-block-bitmap fs g))
      (let* ((bs (fs-block-size fs)) (bm (%octets bs)) (base (%group-first-block fs g))
             (n (%group-block-count fs g)))
        (flet ((mark (b) (when (and (>= b base) (< b (+ base n))) (%set-bit bm (- b base) t))))
          (when (%group-has-super-p fs g)
            (loop for b from base
                    below (+ base 1 (ceiling (* (fs-groups fs) (fs-desc-size fs)) bs) (%u16 (fs-sb fs) #xCE))
                  do (mark b)))
          (mark (%gd-block-bitmap fs g)) (mark (%gd-inode-bitmap fs g))
          (let ((it (%gd-inode-table fs g)))
            (dotimes (k (ceiling (* (fs-inodes-per-group fs) (fs-inode-size fs)) bs)) (mark (+ it k))))
          (loop for i from n below (* 8 bs) do (%set-bit bm i t)))
        bm)))

(defun %mark-blocks (fs runs used)
  "Set (USED t) or clear the bitmap bits of RUNS ((START . LENGTH) ...), keeping the
   descriptors' and superblock's free counts.  Freed blocks are not reused before the
   running transaction commits."
  (let ((by-group (make-hash-table)) (total 0))
    (dolist (r runs)
      (loop for b from (car r) below (+ (car r) (cdr r))
            do (push b (gethash (floor (- b (fs-first-data-block fs)) (fs-blocks-per-group fs)) by-group))
               (when (and (not used) (fs-tx-freed fs)) (setf (gethash b (fs-tx-freed fs)) t))))
    (unless used
      (maphash (lambda (g blocks)
                 (when (fs-tx-freed-groups fs) (setf (gethash g (fs-tx-freed-groups fs)) t))
                 (%hint-freed fs g (- (reduce #'min blocks) (%group-first-block fs g))))
               by-group))
    (maphash
     (lambda (g blocks)
       (let* ((gd (copy-seq (%gd fs g))) (bm (%block-bitmap fs g))
              (base (%group-first-block fs g)) (k 0))
         (dolist (b blocks)
           (let ((i (- b base)))
             (unless (eq (%bit bm i) used) (%set-bit bm i used) (incf k))))
         (%gd-set-field fs gd #x0C #x2C 16 (+ (%gd-free-blocks fs gd) (if used (- k) k)))
         (%put16 gd #x12 (logandc2 (%u16 gd #x12) +bg-block-uninit+))
         (%bitmap-store fs g :block bm gd)
         (%gd-put fs g gd)
         (incf total (if used (- k) k))))
     by-group)
    (%sb-add-free fs total 0)))

;;; ---- inode allocation ----------------------------------------------------------------------

(defun %alloc-inode (fs goal-group directory)
  "A free inode number, marked used (and counted, as a directory when DIRECTORY)."
  (let ((ipg (fs-inodes-per-group fs)) (first-ino (if (zerop (%u32 (fs-sb fs) 76)) 11 (%u32 (fs-sb fs) 84))))
    (dotimes (k (%usable-groups fs) (error "ext4: no free inodes"))
      (let* ((g (mod (+ (min goal-group (1- (%usable-groups fs))) k) (%usable-groups fs))) (gd (copy-seq (%gd fs g))))
        (when (plusp (%gd-free-inodes fs gd))
          (let* ((uninit (and (%uninit-bg-p fs) (logtest (%u16 gd #x12) +bg-inode-uninit+)))
                 ;; an INODE_UNINIT group's bitmap was never written: all free
                 (bm (if uninit
                         (let ((b (%octets (fs-block-size fs))))
                           (loop for i from ipg below (* 8 (fs-block-size fs)) do (%set-bit b i t))
                           b)
                         (%read-block fs (%gd-inode-bitmap fs g))))
                 (used-limit (cond (uninit 0) ((%uninit-bg-p fs) (- ipg (%gd-itable-unused fs gd))) (t ipg)))
                 (idx (or (loop for i from 0 below used-limit
                                when (and (not (%bit bm i)) (>= (+ (* g ipg) i 1) first-ino)) return i)
                          ;; past the initialized part: take the next slot, one more in use
                          (and (< used-limit ipg) (not (%bit bm used-limit)) used-limit))))
            (when idx
              (%set-bit bm idx t)
              (when uninit (%put16 gd #x12 (logandc2 (%u16 gd #x12) +bg-inode-uninit+)))
              (%gd-set-field fs gd #x0E #x2E 16 (1- (%gd-free-inodes fs gd)))
              (when directory (%gd-set-field fs gd #x10 #x30 16 (1+ (%gd-used-dirs fs gd))))
              (when (and (%uninit-bg-p fs) (>= idx used-limit))
                (%gd-set-field fs gd #x1C #x32 16 (- ipg (1+ idx))))
              (%bitmap-store fs g :inode bm gd)
              (%gd-put fs g gd)
              (%sb-add-free fs 0 -1)
              (return (+ (* g ipg) idx 1)))))))))

(defun %free-inode-number (fs ino directory)
  (let* ((ipg (fs-inodes-per-group fs)) (g (floor (1- ino) ipg)) (idx (mod (1- ino) ipg))
         (gd (copy-seq (%gd fs g))) (bm (%read-block fs (%gd-inode-bitmap fs g))))
    (when (%bit bm idx)
      (%set-bit bm idx nil)
      (%gd-set-field fs gd #x0E #x2E 16 (1+ (%gd-free-inodes fs gd)))
      (when directory (%gd-set-field fs gd #x10 #x30 16 (max 0 (1- (%gd-used-dirs fs gd)))))
      (%bitmap-store fs g :inode bm gd)
      (%gd-put fs g gd)
      (%sb-add-free fs 0 1))))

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
    (%put32 in (ecase f (:atime 8) (:ctime #xC) (:mtime #x10) (:dtime #x14)) (ldb (byte 32 0) time))
    (when (and (not (eq f :dtime)) (> (length in) 128) (>= (%u16 in #x80) 24))
      ;; the _extra words: epoch bits 0-1 (for dates past 2038), nanoseconds 0
      (%put32 in (ecase f (:atime #x8C) (:ctime #x84) (:mtime #x88)) (ldb (byte 2 32) time)))))

(defun %new-inode (fs mode uid gid time links)
  "A fresh inode's octets: MODE (type bits included), owner, times, LINKS."
  (let ((in (%octets (fs-inode-size fs))))
    (%put16 in 0 mode)
    (%put16 in 2 (ldb (byte 16 0) uid)) (%put16 in #x78 (ldb (byte 16 16) uid))
    (%put16 in #x18 (ldb (byte 16 0) gid)) (%put16 in #x7A (ldb (byte 16 16) gid))
    (%put16 in #x1A links)
    (%put32 in #x64 (random #x100000000))
    (when (> (fs-inode-size fs) 128)
      (%put16 in #x80 (min 32 (- (fs-inode-size fs) 128)))
      (when (>= (%u16 in #x80) 28) (%put32 in #x90 (ldb (byte 32 0) time))))
    (%set-times in '(:atime :ctime :mtime) time)
    in))

(defun %set-size (in size)
  (%put32 in 4 (ldb (byte 32 0) size)) (%put32 in #x6C (ash size -32)))

;;; ---- extents -------------------------------------------------------------------------------


(defun %extent-entries (runs)
  "RUNS ((LOGICAL PHYSICAL LENGTH [UNINIT]) ...) cut to extents of at most 32768 blocks
   (32767 unwritten)."
  (let ((out nil))
    (dolist (r runs (nreverse out))
      (destructuring-bind (lb pb len &optional uninit) r
        (loop while (plusp len)
              do (let ((k (min len (if uninit 32767 32768))))
                   (push (list lb pb k uninit) out)
                   (incf lb k) (incf pb k) (decf len k)))))))

(defun %put-extent-node (node at entries max depth)
  "An extent header at AT of NODE for ENTRIES (leaf: (LB PB LEN UNINIT); index: (LB BLOCK))."
  (%put16 node at #xF30A) (%put16 node (+ at 2) (length entries)) (%put16 node (+ at 4) max)
  (%put16 node (+ at 6) depth) (%put32 node (+ at 8) 0)
  (loop for e in entries for o from (+ at 12) by 12
        do (if (zerop depth)
               (destructuring-bind (lb pb len uninit) e
                 (%put32 node o lb) (%put16 node (+ o 4) (if uninit (+ len 32768) len))
                 (%put16 node (+ o 6) (ash pb -32)) (%put32 node (+ o 8) (ldb (byte 32 0) pb)))
               (destructuring-bind (lb blk) e
                 (%put32 node o lb) (%put32 node (+ o 4) (ldb (byte 32 0) blk))
                 (%put16 node (+ o 8) (ash blk -32)) (%put16 node (+ o 10) 0)))))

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

(defun %set-extents (fs ino in runs)
  "Make IN's i_block the extent tree of RUNS ((LOGICAL PHYSICAL LENGTH [UNINIT]) ...), the
   old tree's own blocks freed: in the inode for up to 4 extents, else as many levels of
   blocks below it as the extents need (allocated, written with their checksums).  Sets
   the block count (an xattr block counted in it).  IN's generation must be set."
  (let* ((bs (fs-block-size fs))
         (old-tree (and (logtest (%inode-flags in) +flag-extents+) (= (%u16 in #x28) #xF30A)
                        (nth-value 1 (%extent-tree-blocks fs in))))
         (entries (%extent-entries (sort (copy-list runs) #'< :key #'first)))
         (per (floor (- bs 12) 12))
         (tail (+ 12 (* 12 per)))
         (ntree 0))
    (when old-tree (%mark-blocks fs old-tree nil))
    (fill in 0 :start #x28 :end (+ #x28 60))
    ;; bottom up: each level packs the one below into blocks of PER entries until the
    ;; inode's 4 slots hold the top
    (let ((level entries) (depth 0))
      (loop while (> (length level) 4)
            do (let* ((n (ceiling (length level) per))
                      (blocks (loop for r in (%alloc-blocks fs n (floor (1- ino) (fs-inodes-per-group fs)))
                                    nconc (loop for k from 0 below (cdr r) collect (+ (car r) k))))
                      (up nil) (rest level))
                 (incf ntree n)
                 (dolist (b blocks)
                   (let ((chunk (subseq rest 0 (min per (length rest)))) (node (%octets bs)))
                     (setq rest (nthcdr (length chunk) rest))
                     (%put-extent-node node 0 chunk per depth)
                     (when (%metadata-csum-p fs)
                       (%put32 node tail (ext4-crc32c node (%inode-seed fs ino in) 0 tail)))
                     (%write-block fs b node)
                     (push (list (first (first chunk)) b) up)))
                 (setq level (nreverse up) depth (1+ depth))))
      (%put-extent-node in #x28 level 4 depth))
    (let* ((xattr (if (zerop (logior (%u32 in #x68) (%u16 in #x76))) 0 1))
           (blocks (+ ntree xattr (reduce #'+ entries :key #'third)))
           (count (if (logtest (%inode-flags in) #x40000) blocks (* blocks (floor bs 512)))))  ; HUGE_FILE: in blocks
      (%put32 in #x1C (ldb (byte 32 0) count)) (%put16 in #x74 (ldb (byte 16 32) count)))
    (%put32 in #x20 (logior (logandc2 (%inode-flags in) +flag-inline-data+) +flag-extents+))))

(defun %mapping (fs in)
  "An extent inode's runs ((LOGICAL PHYSICAL LENGTH UNINIT) ...) by logical block."
  (if (and (logtest (%inode-flags in) +flag-extents+) (= (%u16 in #x28) #xF30A))
      (mapcar #'copy-list (%inode-runs fs in))
      nil))

(defun %merge-runs (runs)
  "RUNS by logical block, neighbours that continue each other (logically and physically,
   and alike in UNINIT) joined."
  (let ((out nil))
    (dolist (r (sort (mapcar #'copy-list runs) #'< :key #'first) (nreverse out))
      (let ((p (first out)))
        (if (and p (= (+ (first p) (third p)) (first r)) (= (+ (second p) (third p)) (second r))
                 (eq (fourth p) (fourth r)))
            (incf (third p) (third r))
            (push r out))))))

(defun %runs-cut (runs from)
  "RUNS with every block at logical FROM or past it left out; second value, those blocks
   as ((START . LENGTH) ...)."
  (let ((keep nil) (drop nil))
    (dolist (r runs)
      (destructuring-bind (lb pb len u) r
        (cond ((>= lb from) (push (cons pb len) drop))
              ((> (+ lb len) from)
               (push (list lb pb (- from lb) u) keep)
               (push (cons (+ pb (- from lb)) (- (+ lb len) from)) drop))
              (t (push r keep)))))
    (values (nreverse keep) drop)))

;;; ---- an inode's blocks, for freeing ---------------------------------------------------------

(defun %blockmap-all-blocks (fs in)
  "A block-mapped inode's data and indirect blocks, as ((START . 1) ...)."
  (let ((acc nil) (per (floor (fs-block-size fs) 4)))
    (labels ((walk (b level)
               (unless (zerop b)
                 (push (cons b 1) acc)
                 (let ((blk (%read-block fs b)))
                   (dotimes (i per)
                     (let ((c (%u32 blk (* 4 i))))
                       (unless (zerop c)
                         (if (zerop level) (push (cons c 1) acc) (walk c (1- level))))))))))
      (dotimes (i 12) (let ((b (%u32 in (+ #x28 (* 4 i))))) (unless (zerop b) (push (cons b 1) acc))))
      (walk (%u32 in (+ #x28 48)) 0)
      (walk (%u32 in (+ #x28 52)) 1)
      (walk (%u32 in (+ #x28 56)) 2))
    acc))

(defun %fast-symlink-p (fs in)
  (and (eq (%inode-type in) :symlink)
       (not (logtest (%inode-flags in) (logior +flag-extents+ +flag-inline-data+)))
       (zerop (- (%u32 in #x1C) (if (zerop (%u32 in #x68)) 0 (floor (fs-block-size fs) 512))))))

(defun %inode-all-blocks (fs in)
  "Every block inode IN holds for its contents (not its xattr block)."
  (cond ((logtest (%inode-flags in) +flag-inline-data+) nil)
        ((%fast-symlink-p fs in) nil)
        ((member (%inode-type in) '(:char :block :fifo :socket)) nil)
        ((logtest (%inode-flags in) +flag-extents+) (%extent-tree-blocks fs in))
        (t (%blockmap-all-blocks fs in))))

(defun %drop-xattr-block (fs in)
  "IN's extended-attribute block, one reference fewer (freed with the last)."
  (let ((b (logior (%u32 in #x68) (ash (%u16 in #x76) 32))))
    (unless (zerop b)
      (let* ((blk (%read-block fs b)) (refs (%u32 blk 4)))
        (if (<= refs 1)
            (%mark-blocks fs (list (cons b 1)) nil)
            (progn
              (%put32 blk 4 (1- refs))
              (when (%metadata-csum-p fs)
                (let ((le (%octets 8)))
                  (%put32 le 0 (ldb (byte 32 0) b)) (%put32 le 4 (ash b -32))
                  (%put32 blk #x10 0)
                  (%put32 blk #x10 (ext4-crc32c blk (ext4-crc32c le (fs-csum-seed fs))))))
              (%write-block fs b blk))))
      (%put32 in #x68 0) (%put16 in #x76 0))))

(defun %release-inode (fs ino in time)
  "Inode INO (octets IN) has no names left: its blocks and number freed, deleted at TIME."
  (let ((dirp (eq (%inode-type in) :directory)))
    (let ((blocks (%inode-all-blocks fs in))) (when blocks (%mark-blocks fs blocks nil)))
    (%drop-xattr-block fs in)
    (%put16 in #x1A 0)
    (%set-times in '(:dtime) time)
    (%inode-put fs ino in)
    (%free-inode-number fs ino dirp)))

;;; ---- data -----------------------------------------------------------------------------------

(defun %write-into (fs in pos octets)
  "OCTETS at byte POS of extent inode IN's contents: existing written blocks rewritten in
   place, the rest allocated.  Returns the new runs (IN's tree is the caller's to set) and
   whether any were allocated."
  (let* ((bs (fs-block-size fs))
         (end (+ pos (length octets)))
         (b0 (floor pos bs)) (b1 (ceiling end bs))
         (runs (%mapping fs in))
         (missing nil))
    (when (<= end pos) (return-from %write-into (values runs nil)))
    ;; blocks already holding data: rewritten in place
    (loop for lb from b0 below b1
          do (let ((r (find-if (lambda (r) (and (<= (first r) lb) (< lb (+ (first r) (third r))))) runs)))
               (if (and r (not (fourth r)))
                   (let* ((pb (+ (second r) (- lb (first r))))
                          (blk (if (or (< (* lb bs) pos) (> (* (1+ lb) bs) end)) (%read-block fs pb) (%octets bs))))
                     (%copy-into-block blk lb bs pos octets)
                     (%write-data-blocks fs pb blk))
                   (push lb missing))))
    (setq missing (nreverse missing))
    (when missing
      ;; unwritten extents' blocks are dropped from the map and freed; every missing
      ;; block gets a fresh one, as few runs as can be
      (let ((unwritten nil))
        (setq runs (let ((out nil))
                     (dolist (r runs (nreverse out))
                       (if (and (fourth r) (some (lambda (lb) (and (<= (first r) lb) (< lb (+ (first r) (third r))))) missing))
                           (loop for k from 0 below (third r)
                                 do (let ((lb (+ (first r) k)))
                                      (if (member lb missing)
                                          (push (cons (+ (second r) k) 1) unwritten)
                                          (push (list lb (+ (second r) k) 1 t) out))))
                           (push r out)))))
        (when unwritten (%mark-blocks fs unwritten nil)))
      (let* ((fresh (%alloc-blocks fs (length missing) (floor (1- (%inode-number-hint in fs)) (fs-inodes-per-group fs))))
             (pbs (loop for r in fresh nconc (loop for k from 0 below (cdr r) collect (+ (car r) k)))))
        (loop for lb in missing for pb in pbs
              do (let ((blk (%octets bs)))
                   (%copy-into-block blk lb bs pos octets)
                   (%write-data-blocks fs pb blk)
                   (push (list lb pb 1 nil) runs)))))
    (values (%merge-runs runs) (and missing t))))

(defvar *ino-hint* 1)
(defun %inode-number-hint (in fs) (declare (ignore in fs)) *ino-hint*)

(defun %copy-into-block (blk lb bs pos octets)
  "The part of OCTETS (at byte POS of the file) that falls in logical block LB, into BLK."
  (let* ((bstart (* lb bs)) (bend (+ bstart bs))
         (s (max bstart pos)) (e (min bend (+ pos (length octets)))))
    (when (< s e) (replace blk octets :start1 (- s bstart) :start2 (- s pos) :end2 (- e pos)))))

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

(defun %dir-entries-of-block (fs blk)
  "The live entries of a directory leaf block: ((OCTETS INO FT) ...)."
  (let ((end (if (%dir-tail-p fs blk) (- (fs-block-size fs) 12) (fs-block-size fs))) (o 0) (acc nil))
    (loop while (< o end)
          do (let ((ino (%u32 blk o)) (rec (%u16 blk (+ o 4))) (nl (aref blk (+ o 6))))
               (when (< rec 8) (return))
               (when (and (plusp ino) (plusp nl))
                 (push (list (subseq blk (+ o 8) (+ o 8 nl)) ino (aref blk (+ o 7))) acc))
               (incf o rec)))
    (nreverse acc)))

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

(defun %dx-version (fs root)
  (let ((v (aref root #x1C)))
    (if (and (<= v 2) (logtest (%u32 (fs-sb fs) #x160) #x2)) (+ v 3) v)))

(defun %dx-path (fs runs name-octets)
  "The htree walk for NAME-OCTETS: the leaf's logical block, its hash, and the index
   nodes passed, innermost first: ((LOGICAL-BLOCK AT POSITION) ...)."
  (let* ((root (%read-block fs (%logical->physical runs 0)))
         (hash (%dx-hash fs name-octets (%dx-version fs root)))
         (levels (aref root #x1E))
         (frames nil))
    (labels ((pick (node at)
               ;; entries at AT: count at AT+2, entry i>0 = (hash, block) at AT+8i
               (let ((count (%u16 node (+ at 2))) (pos 0))
                 (loop for i from 1 below count
                       do (if (<= (%u32 node (+ at (* 8 i))) hash) (setq pos i) (return)))
                 (values (%u32 node (+ at (* 8 pos) 4)) pos))))
      (let ((at (+ #x18 (aref root #x1D))) (lb 0) (node root))
        (dotimes (l (1+ levels))
          (multiple-value-bind (child pos) (pick node at)
            (push (list lb at pos) frames)
            (setq lb child)
            (when (< l levels)
              (setq node (%read-block fs (%logical->physical runs child)) at 8))))
        (values lb hash frames)))))

(defun %dx-put-node (fs dir-ino dir-in pb node at)
  "Write index node NODE (count/limit at AT), with its dx_tail checksum."
  (when (%metadata-csum-p fs)
    (let* ((limit (%u16 node at)) (count (%u16 node (+ at 2)))
           (tail (+ at (* 8 limit))))
      (when (<= (+ tail 8) (fs-block-size fs))
        (let ((c (ext4-crc32c node (%inode-seed fs dir-ino dir-in) 0 (+ at (* 8 count)))))
          (setq c (ext4-crc32c node c tail (+ tail 4)))
          (setq c (ext4-crc32c (%octets 4) c))     ; and the checksum field, as zero (ext4_dx_csum)
          (%put32 node (+ tail 4) c)))))
  (%write-block fs pb node))

(defun %dir-append-block (fs dir-ino dir-in blk)
  "Add BLK as directory DIR-INO's next block; its physical block number.  DIR-IN is
   updated (size, extents) but not written."
  (let* ((bs (fs-block-size fs))
         (nblocks (ceiling (%inode-size fs dir-in) bs))
         (new (car (first (%alloc-blocks fs 1 (floor (1- dir-ino) (fs-inodes-per-group fs))))))
         (runs (%merge-runs (cons (list nblocks new 1 nil) (%mapping fs dir-in)))))
    (%dir-block-put fs dir-ino dir-in new blk)
    (%set-extents fs dir-ino dir-in runs)
    (%set-size dir-in (* bs (1+ nblocks)))
    new))

(defun %dx-split-insert (fs dir-ino dir-in runs octets ino ft)
  "Insert into an htree directory whose leaf for OCTETS is full: split the leaf (its
   upper half by hash into a new block), index the new block, insert."
  (multiple-value-bind (lb hash frames) (%dx-path fs runs octets)
    (declare (ignore hash))
    (let* ((root (%read-block fs (%logical->physical runs 0)))
           (version (%dx-version fs root))
           (pb (%logical->physical runs lb))
           (entries (mapcar (lambda (e) (cons (%dx-hash fs (first e) version) e))
                            (%dir-entries-of-block fs (%read-block fs pb))))
           (sorted (sort entries #'< :key #'car))
           (half (floor (length sorted) 2))
           (split-hash (car (nth half sorted)))
           (continued (and (plusp half) (= split-hash (car (nth (1- half) sorted)))))
           (low (subseq sorted 0 half)) (high (nthcdr half sorted))
           (frame (first frames))
           (node-lb (first frame)) (at (second frame)) (pos (third frame))
           (node-pb (%logical->physical runs node-lb))
           (node (%read-block fs node-pb)))
      (when (>= (%u16 node (+ at 2)) (%u16 node at))
        (error "ext4: the htree index for ~s is full (index splitting is not supported)" (%utf8 octets 0 (length octets))))
      (flet ((fill-block (es)
               (let ((blk (%empty-dir-block fs)))
                 (dolist (e es blk)
                   (destructuring-bind (h name eino eft) e
                     (declare (ignore h))
                     (setq blk (%dir-insert-in-block fs blk name eino eft)))))))
        (let* ((nblocks (ceiling (%inode-size fs dir-in) (fs-block-size fs)))
               (lowblk (fill-block low)) (highblk (fill-block high)))
          ;; the new entry into whichever half its hash belongs to
          (let ((h (%dx-hash fs octets version)))
            (if (>= h split-hash)
                (setq highblk (or (%dir-insert-in-block fs highblk octets ino ft) (error "ext4: htree split left no room")))
                (setq lowblk (or (%dir-insert-in-block fs lowblk octets ino ft) (error "ext4: htree split left no room")))))
          (%dir-block-put fs dir-ino dir-in pb lowblk)
          (%dir-append-block fs dir-ino dir-in highblk)
          ;; index entry (split-hash, new logical block) after POS
          (let* ((count (%u16 node (+ at 2))) (ins (+ at (* 8 (1+ pos)))))
            (replace node node :start1 (+ ins 8) :start2 ins :end2 (+ at (* 8 count)))
            (%put32 node ins (logior split-hash (if continued 1 0)))
            (%put32 node (+ ins 4) nblocks)
            (%put16 node (+ at 2) (1+ count))
            (%dx-put-node fs dir-ino dir-in node-pb node at)))))))

(defun %dir-check (fs dir-ino name)
  "Signal now, before anything is allocated, if NAME cannot go into DIR-INO."
  (let* ((dir-in (%inode fs dir-ino)) (octets (%utf8-octets name)))
    (when (or (zerop (length octets)) (> (length octets) 255) (find (char-code #\/) octets)
              (member name '("." "..") :test #'string=))
      (error "ext4: ~s is not a usable name" name))
    (when (logtest (%inode-flags dir-in) +flag-inline-data+)
      (error "ext4: directories with inline data are not writable here"))
    (unless (logtest (%inode-flags dir-in) +flag-extents+)
      (error "ext4: directories with block maps are not writable here"))))

(defun %dir-add (fs dir-ino name ino file-type time)
  "Add NAME -> INO to directory DIR-INO, and set its change times to TIME."
  (%dir-check fs dir-ino name)
  (let* ((dir-in (%inode fs dir-ino))
         (octets (%utf8-octets name))
         (ft (if (logtest (fs-incompat fs) +incompat-filetype+) file-type 0))
         (runs (%inode-runs fs dir-in))
         (nblocks (ceiling (%inode-size fs dir-in) (fs-block-size fs))))
    (if (logtest (%inode-flags dir-in) +flag-index+)
        (let* ((lb (%dx-path fs runs octets)) (pb (%logical->physical runs lb))
               (blk (%dir-insert-in-block fs (%read-block fs pb) octets ino ft)))
          (if blk
              (%dir-block-put fs dir-ino dir-in pb blk)
              (progn (%dx-split-insert fs dir-ino dir-in runs octets ino ft)
                     (setq dir-in (%inode-after-split fs dir-ino dir-in)))))
        (unless (dotimes (lb nblocks nil)
                  (let* ((pb (%logical->physical runs lb))
                         (blk (and pb (%dir-insert-in-block fs (%read-block fs pb) octets ino ft))))
                    (when blk (%dir-block-put fs dir-ino dir-in pb blk) (return t))))
          (%dir-append-block fs dir-ino dir-in (%dir-insert-in-block fs (%empty-dir-block fs) octets ino ft))))
    (%set-times dir-in '(:ctime :mtime) time)
    (%inode-put fs dir-ino dir-in)))

(defun %inode-after-split (fs dir-ino dir-in) (declare (ignore fs dir-ino)) dir-in)

(defun %dir-remove (fs dir-ino name time)
  "Take NAME out of directory DIR-INO: (INO FILE-TYPE) it named, or NIL."
  (let* ((dir-in (%inode fs dir-ino))
         (octets (%utf8-octets name))
         (bs (fs-block-size fs)))
    (when (logtest (%inode-flags dir-in) +flag-inline-data+)
      (error "ext4: directories with inline data are not writable here"))
    (dolist (r (%inode-runs fs dir-in) nil)
      (destructuring-bind (lb pb len u) r
        (unless u
          (dotimes (k len)
            (when (< (* (+ lb k) bs) (%inode-size fs dir-in))
              (let* ((p (+ pb k)) (blk (%read-block fs p))
                     (end (if (%dir-tail-p fs blk) (- bs 12) bs)) (o 0) (prev nil))
                (loop while (< o end)
                      do (let ((ino (%u32 blk o)) (rec (%u16 blk (+ o 4))) (nl (aref blk (+ o 6))))
                           (when (< rec 8) (return))
                           (when (and (plusp ino) (= nl (length octets))
                                      (not (mismatch blk octets :start1 (+ o 8) :end1 (+ o 8 nl))))
                             (let ((ft (aref blk (+ o 7))))
                               (if prev
                                   (%put16 blk (+ prev 4) (+ (%u16 blk (+ prev 4)) rec))
                                   (%put32 blk o 0))
                               (%dir-block-put fs dir-ino dir-in p blk)
                               (%set-times dir-in '(:ctime :mtime) time)
                               (%inode-put fs dir-ino dir-in)
                               (return-from %dir-remove (list ino ft))))
                           (setq prev o)
                           (incf o rec)))))))))))

(defun %dir-empty-p (fs ino)
  (every (lambda (e) (member (first e) '("." "..") :test #'string=)) (%directory-entries fs ino)))

(defun %dir-set-dotdot (fs dir-ino parent)
  "Point directory DIR-INO's \"..\" at PARENT."
  (let* ((dir-in (%inode fs dir-ino)))
    (if (logtest (%inode-flags dir-in) +flag-inline-data+)
        (progn (%put32 dir-in #x28 parent) (%inode-put fs dir-ino dir-in))
        (let* ((pb (%logical->physical (%inode-runs fs dir-in) 0)) (blk (%read-block fs pb))
               (o (%u16 blk 4)))
          (%put32 blk o parent)
          (if (logtest (%inode-flags dir-in) +flag-index+)
              ;; an htree root: its dx_tail checksum covers ".." too
              (%dx-put-node fs dir-ino dir-in pb blk (+ #x18 (aref blk #x1D)))
              (%dir-block-put fs dir-ino dir-in pb blk))))))

(defun %add-links (fs ino delta time)
  (let ((in (%inode fs ino)))
    (let ((n (+ (%u16 in #x1A) delta)))
      ;; dir_nlink: a directory past 65000 links counts 1 ("many")
      (%put16 in #x1A (cond ((= (%u16 in #x1A) 1) (if (eq (%inode-type in) :directory) 1 n))
                            ((>= n 65000) 1)
                            (t (max 0 n)))))
    (%set-times in '(:ctime) time)
    (%inode-put fs ino in)))

;;; ---- paths --------------------------------------------------------------------------------------

(defun %split-parent (path)
  (let ((parts (%split-path path)))
    (unless parts (error "ext4: ~s names no file" path))
    (values (format nil "/~{~a~^/~}" (butlast parts)) (car (last parts)))))

(defun %parent-dir (fs path)
  "The parent directory's inode number and the leaf name of PATH."
  (multiple-value-bind (dir name) (%split-parent path)
    (let ((dino (ext4-lookup fs dir)))
      (unless (and dino (eq (%inode-type (%inode fs dino)) :directory)) (error "ext4: no directory ~s" dir))
      (values dino name))))

(defun %entry (fs dir-ino name)
  "(NAME TYPE INO) of NAME in DIR-INO, or NIL."
  (find name (%directory-entries fs dir-ino) :key #'first :test #'string=))

(defun %ft-of (type) (ecase type (:file 1) (:directory 2) (:char 3) (:block 4) (:fifo 5) (:socket 6) (:symlink 7) (:unknown 0)))

;;; ---- the operations ------------------------------------------------------------------------------

(defun %make-file (fs dir-ino name mode uid gid time)
  "A new empty regular file NAME in DIR-INO: its inode number."
  (%dir-check fs dir-ino name)
  (let* ((ino (%alloc-inode fs (floor (1- dir-ino) (fs-inodes-per-group fs)) nil))
         (in (%new-inode fs (logior #x8000 (logand mode #o7777)) uid gid time 1)))
    (%set-extents fs ino in nil)
    (%inode-put fs ino in)
    (%dir-add fs dir-ino name ino 1 time)
    ino))

(defvar *link-chain* nil)

(defun %file-ino (fs path &key create (mode #o644) (uid 0) (gid 0) (time (%now)))
  (multiple-value-bind (dino name) (%parent-dir fs path)
    (let ((e (%entry fs dino name)))
      (cond ((and e (eq (second e) :symlink))
             (or (ext4-lookup fs path)
                 ;; a dangling link: open(O_CREAT) makes its target
                 (let* ((target (%symlink-target fs (%inode fs (third e))))
                        (to (if (and (plusp (length target)) (char= (char target 0) #\/))
                                target
                                (format nil "~a/~a" (%split-parent path) target))))
                   (when (> (length *link-chain*) 40) (error "ext4: too many levels of symbolic links at ~s" path))
                   (let ((*link-chain* (cons path *link-chain*)))
                     (%file-ino fs to :create create :mode mode :uid uid :gid gid :time time)))))
            (e (unless (eq (%inode-type (%inode fs (third e))) :file) (error "ext4: ~s is not a regular file" path))
               (third e))
            (create (%make-file fs dino name mode uid gid time))
            (t (error "ext4: no file ~s" path))))))

(defun %prepare-contents (fs ino in)
  "IN ready for extent writes: inline data moved out, a block map refused."
  (cond ((logtest (%inode-flags in) +flag-inline-data+)
         (let ((data (%inode-data fs in)))
           (fill in 0 :start #x28 :end (+ #x28 60))
           (%put32 in #x20 (logandc2 (%inode-flags in) +flag-inline-data+))
           (%set-extents fs ino in nil)
           (%set-size in 0)
           data))
        ((not (logtest (%inode-flags in) +flag-extents+))
         (if (and (zerop (%inode-size fs in)) (null (%blockmap-all-blocks fs in)))
             (progn (%set-extents fs ino in nil) nil)
             (error "ext4: inode ~d has a block map; its contents are read-only here" ino)))
        (t nil)))

(defun %write-range-ino (fs ino pos octets time)
  (let* ((in (%inode fs ino)) (moved (%prepare-contents fs ino in)))
    (when moved
      (multiple-value-bind (runs) (let ((*ino-hint* ino)) (%write-into fs in 0 moved))
        (%set-extents fs ino in runs) (%set-size in (length moved))))
    (when (> pos (%inode-size fs in)) (%zero-tail fs in))
    (multiple-value-bind (runs allocated) (let ((*ino-hint* ino)) (%write-into fs in pos octets))
      (when (or allocated moved) (%set-extents fs ino in runs))
      (%set-size in (max (%inode-size fs in) (+ pos (length octets))))
      (%set-times in '(:mtime :ctime) time)
      (%inode-put fs ino in))))

(defun %zero-tail (fs in)
  "Zero the bytes past the end of IN's last block, before the file grows over them.
   They are past the end until the operation commits, so a crash cannot show them."
  (let* ((bs (fs-block-size fs)) (size (%inode-size fs in)) (lb (floor size bs)))
    (when (plusp (mod size bs))
      (let ((r (find-if (lambda (r) (and (<= (first r) lb) (< lb (+ (first r) (third r))))) (%mapping fs in))))
        (when (and r (not (fourth r)))
          (let* ((pb (+ (second r) (- lb (first r)))) (blk (%read-block fs pb)))
            (unless (every #'zerop (subseq blk (mod size bs)))
              (fill blk 0 :start (mod size bs))
              (%write-data-blocks fs pb blk))))))))

(defun %truncate-ino (fs ino size time)
  (let* ((in (%inode fs ino)) (moved (%prepare-contents fs ino in)) (bs (fs-block-size fs)))
    (when moved
      (let ((keep (subseq moved 0 (min size (length moved)))))
        (multiple-value-bind (runs) (let ((*ino-hint* ino)) (%write-into fs in 0 keep))
          (%set-extents fs ino in runs))))
    (when (< size (%inode-size fs in))
      (multiple-value-bind (keep drop) (%runs-cut (%mapping fs in) (ceiling size bs))
        (when drop (%mark-blocks fs drop nil))
        (%set-extents fs ino in keep)))
    ;; the old last block's bytes past the end are zeroed when the file grows over them
    (when (> size (%inode-size fs in)) (%zero-tail fs in))
    (%set-size in size)
    (%set-times in '(:mtime :ctime) time)
    (%inode-put fs ino in)))

(defun ext4-write-file (fs path octets &key (mode #o644) (uid 0) (gid 0) mtime)
  "Make the regular file at PATH hold OCTETS: a new file in an existing directory, or new
   contents for the one there.  The inode number."
  (%check-writable fs)
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))) (time (or mtime (%now))))
    (%with-tx (fs)
      (let ((ino (%file-ino fs path :create t :mode mode :uid uid :gid gid :time time)))
        (%truncate-ino fs ino 0 time)
        (%write-range-ino fs ino 0 octets time)
        ino))))

(defun ext4-write-range (fs path pos octets)
  "OCTETS into the file at PATH from byte POS (the file made if it is not there, grown
   if they go past its end; a gap reads as zeros).  The number of bytes written."
  (%check-writable fs)
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))) (time (%now)))
    (%with-tx (fs)
      (%write-range-ino fs (%file-ino fs path :create t :time time) pos octets time)
      (length octets))))

(defun ext4-truncate (fs path size)
  "Make the file at PATH SIZE bytes long: cut, or extended with a gap that reads as zeros."
  (%check-writable fs)
  (let ((time (%now)))
    (%with-tx (fs) (%truncate-ino fs (%file-ino fs path :time time) size time) size)))

(defun ext4-mkdir (fs path &key (mode #o755) (uid 0) (gid 0))
  "Make the directory PATH (its parent must exist).  The inode number."
  (%check-writable fs)
  (let ((time (%now)))
    (%with-tx (fs)
      (multiple-value-bind (pino name) (%parent-dir fs path)
        (when (%entry fs pino name) (error "ext4: ~s already exists" path))
        (%dir-check fs pino name)
        (let* ((ino (%alloc-inode fs (floor (1- pino) (fs-inodes-per-group fs)) t))
               (in (%new-inode fs (logior #x4000 (logand mode #o7777)) uid gid time 2))
               (bs (fs-block-size fs))
               (blk (%empty-dir-block fs))
               (ft (if (logtest (fs-incompat fs) +incompat-filetype+) 2 0)))
          (setq blk (%dir-insert-in-block fs blk (%utf8-octets ".") ino ft))
          (setq blk (%dir-insert-in-block fs blk (%utf8-octets "..") pino ft))
          (let ((pb (car (first (%alloc-blocks fs 1 (floor (1- ino) (fs-inodes-per-group fs)))))))
            (%set-extents fs ino in (list (list 0 pb 1 nil)))
            (%set-size in bs)
            (%dir-block-put fs ino in pb blk))
          (%inode-put fs ino in)
          (%dir-add fs pino name ino 2 time)
          (%add-links fs pino 1 time)
          ino)))))

(defun %unlink-entry (fs dir-ino name time &key allow-dir)
  "Remove NAME from DIR-INO, and its inode with its last link.  (INO TYPE) removed."
  (let* ((e (or (%entry fs dir-ino name) (error "ext4: no ~s to remove" name)))
         (ino (third e)) (in (%inode fs ino)) (type (%inode-type in)))
    (when (eq type :directory)
      (unless allow-dir (error "ext4: ~s is a directory" name))
      (unless (%dir-empty-p fs ino) (error "ext4: directory ~s is not empty" name)))
    (%dir-remove fs dir-ino name time)
    (if (eq type :directory)
        (progn (%add-links fs dir-ino -1 time)
               (%release-inode fs ino (%inode fs ino) time))
        (let ((links (%u16 in #x1A)))
          (if (<= links 1)
              (%release-inode fs ino in time)
              (%add-links fs ino -1 time))))
    (list ino type)))

(defun ext4-delete (fs path)
  "Remove the file, symlink or empty directory at PATH (not following a final symlink)."
  (%check-writable fs)
  (let ((time (%now)))
    (%with-tx (fs)
      (multiple-value-bind (dino name) (%parent-dir fs path)
        (%unlink-entry fs dino name time :allow-dir t)
        t))))

(defun %inside-p (fs dir-ino maybe-ancestor)
  "Is directory DIR-INO MAYBE-ANCESTOR or below it?"
  (loop repeat 4096
        do (when (= dir-ino maybe-ancestor) (return t))
           (when (= dir-ino 2) (return nil))
           (let ((up (third (%entry fs dir-ino ".."))))
             (when (or (null up) (= up dir-ino)) (return nil))
             (setq dir-ino up))))

(defun ext4-rename (fs from to)
  "Rename FROM to TO, as rename(2): TO, if there, is replaced (a directory only by a
   directory, and only an empty one); a directory may move to another parent."
  (%check-writable fs)
  (let ((time (%now)))
    (%with-tx (fs)
      (multiple-value-bind (fdir fname) (%parent-dir fs from)
        (multiple-value-bind (tdir tname) (%parent-dir fs to)
          (let* ((e (or (%entry fs fdir fname) (error "ext4: no ~s" from)))
                 (ino (third e)) (in (%inode fs ino)) (type (%inode-type in))
                 (old (%entry fs tdir tname)))
            (when (and (= fdir tdir) (string= fname tname)) (return-from ext4-rename t))
            (when (and old (= (third old) ino)) ; two names of one file: drop FROM
              (%unlink-entry fs fdir fname time) (return-from ext4-rename t))
            (when (and (eq type :directory) (%inside-p fs tdir ino))
              (error "ext4: cannot move ~s inside itself" from))
            (%dir-check fs tdir tname)
            (when old
              (let ((otype (%inode-type (%inode fs (third old)))))
                (cond ((and (eq type :directory) (not (eq otype :directory))) (error "ext4: ~s is not a directory" to))
                      ((and (not (eq type :directory)) (eq otype :directory)) (error "ext4: ~s is a directory" to)))
                (%unlink-entry fs tdir tname time :allow-dir t)))
            (%dir-add fs tdir tname ino (%ft-of type) time)
            (%dir-remove fs fdir fname time)
            (let ((in (%inode fs ino))) (%set-times in '(:ctime) time) (%inode-put fs ino in))
            (when (and (eq type :directory) (/= fdir tdir))
              (%dir-set-dotdot fs ino tdir)
              (%add-links fs fdir -1 time)
              (%add-links fs tdir 1 time))
            t))))))

(defun ext4-symlink (fs path target)
  "Make PATH a symbolic link to TARGET (a string).  The inode number."
  (%check-writable fs)
  (let ((time (%now)) (octets (%utf8-octets target)))
    (when (zerop (length octets)) (error "ext4: an empty symlink target"))
    (%with-tx (fs)
      (multiple-value-bind (dino name) (%parent-dir fs path)
        (when (%entry fs dino name) (error "ext4: ~s already exists" path))
        (%dir-check fs dino name)
        (let* ((ino (%alloc-inode fs (floor (1- dino) (fs-inodes-per-group fs)) nil))
               (in (%new-inode fs (logior #xA000 #o777) 0 0 time 1)))
          (if (< (length octets) 60)
              (replace in octets :start1 #x28)  ; a fast symlink: the target in i_block
              (let ((*ino-hint* ino))
                (%set-extents fs ino in nil)
                (%set-extents fs ino in (%write-into fs in 0 octets))))
          (%set-size in (length octets))
          (%inode-put fs ino in)
          (%dir-add fs dino name ino 7 time)
          ino)))))

(defun ext4-link (fs existing new)
  "A second name NEW for the file EXISTING."
  (%check-writable fs)
  (let ((time (%now)))
    (%with-tx (fs)
      (let ((ino (or (%resolve fs existing :follow-last nil) (error "ext4: no ~s" existing))))
        (when (eq (%inode-type (%inode fs ino)) :directory) (error "ext4: ~s is a directory" existing))
        (multiple-value-bind (dino name) (%parent-dir fs new)
          (when (%entry fs dino name) (error "ext4: ~s already exists" new))
          (%dir-add fs dino name ino (%ft-of (%inode-type (%inode fs ino))) time)
          (%add-links fs ino 1 time)
          ino)))))
