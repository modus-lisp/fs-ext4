;;;; lib/ext4.lisp -- ext2, ext3 and ext4 reader (pure CL, no FFI).
;;;;
;;;; A filesystem is a byte vector (the partition) or a device you supply -- a
;;;; function that reads N bytes at a byte offset -- so it works on an image file,
;;;; a disk a bare machine reads with its own driver, or anything else.  Nothing is
;;;; mounted and nothing needs root.
;;;;
;;;;   (ext4-open source)            -> a filesystem.  SOURCE: an (unsigned-byte 8)
;;;;                                    vector, or (make-ext4-device :read FN ...).
;;;;   (ext4-lookup fs path)         -> the inode number at PATH, or NIL
;;;;   (ext4-stat fs path)           -> a plist (:inode :type :mode :size :links
;;;;                                    :uid :gid :mtime ...), or NIL
;;;;   (ext4-directory fs path)      -> ((NAME TYPE INODE) ...), "." and ".." left out
;;;;   (ext4-read-file fs path)      -> the file's bytes, or NIL
;;;;   (ext4-read-range fs path pos n) -> N of them from POS on, fewer at the end
;;;;   (ext4-read-link fs path)      -> a symlink's target, or NIL
;;;;   (ext4-journal-state fs)       -> :none, :clean or :needs-recovery
;;;;
;;;; Writing (lib/ext4-write.lisp): EXT4-REPLAY-JOURNAL, EXT4-WRITE-FILE.
;;;; Shrinking (lib/ext4-resize.lisp): EXT4-SHRINK, EXT4-SHRINK-PLAN, EXT4-LARGEST-SHRINK.
;;;;
;;;; Paths are "/"-separated from the root; symlinks inside a path are followed
;;;; (relative and absolute), up to 40 of them.  TYPE is :file :directory :symlink
;;;; :char :block :fifo :socket or :unknown.
;;;;
;;;; THE JOURNAL.  A filesystem whose journal still holds committed transactions
;;;; (the superblock's RECOVER flag: a machine that lost power, or a filesystem
;;;; open now) is read THROUGH it: EXT4-OPEN replays the journal into an overlay in
;;;; memory -- the blocks a mount would write -- and every read sees those.  The
;;;; device is not written.  Writing (lib/ext4-write.lisp) replays it for real first.
;;;;
;;;; Supported: 1, 2 and 4 KB blocks (and up to 64 KB), 32- and 64-bit block
;;;; numbers, flex_bg, extents and the old block maps, htree directories (read as
;;;; their leaf blocks), inline data, fast and slow symlinks, metadata_csum (read
;;;; without checking; the writer computes them), and jbd2 v2/v3 journals.  Not:
;;;; encryption, casefolded lookup (names compare exactly), bigalloc, external
;;;; journals.

(defpackage #:fs-ext4
  (:use #:cl)
  (:export #:ext4-open #:make-ext4-device #:ext4-device-p
           #:ext4-lookup #:ext4-stat #:ext4-directory #:ext4-read-file #:ext4-read-range #:ext4-read-link
           #:ext4-journal-state #:ext4-block-size #:ext4-label #:ext4-uuid #:ext4-features
           ;; writing, lib/ext4-write.lisp
           #:ext4-write-file #:ext4-write-range #:ext4-truncate #:ext4-mkdir #:ext4-delete
           #:ext4-rename #:ext4-symlink #:ext4-link #:ext4-sync #:ext4-replay-journal #:ext4-crc32c
           ;; shrinking, lib/ext4-resize.lisp
           #:ext4-shrink #:ext4-shrink-plan #:ext4-largest-shrink
           ;; lib/ext4-format.lisp, lib/ext4-mount.lisp
           #:ext4-format #:ext4-filesystem #:ext4-device-size))

(in-package #:fs-ext4)

;;; ---- devices ------------------------------------------------------------------

(defstruct (ext4-device (:constructor make-ext4-device (&key read write flush size)))
  "READ (byte-offset count) -> COUNT octets.  WRITE (byte-offset octets) and FLUSH
   () for writing, else NIL.  SIZE in bytes, or NIL if unknown."
  read write flush size)

(defun %octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun %vector-device (bytes)
  (make-ext4-device
   :read (lambda (off n)
           (when (> (+ off n) (length bytes))
             (error "ext4: read past the end of the volume (~d bytes at ~d)" n off))
           (let ((v (%octets n))) (replace v bytes :start2 off :end2 (+ off n)) v))
   :write (lambda (off octets) (replace bytes octets :start1 off))
   :flush (lambda () nil)
   :size (length bytes)))

;;; ---- bytes ------------------------------------------------------------------------

(declaim (inline %u8))
(defun %u8 (v o) (aref v o))
(defun %u16 (v o) (logior (aref v o) (ash (aref v (+ o 1)) 8)))
(defun %u32 (v o) (logior (aref v o) (ash (aref v (+ o 1)) 8) (ash (aref v (+ o 2)) 16) (ash (aref v (+ o 3)) 24)))
(defun %u64 (v o) (logior (%u32 v o) (ash (%u32 v (+ o 4)) 32)))
(defun %be32 (v o) (logior (ash (aref v o) 24) (ash (aref v (+ o 1)) 16) (ash (aref v (+ o 2)) 8) (aref v (+ o 3))))
(defun %put16 (v o x) (setf (aref v o) (ldb (byte 8 0) x) (aref v (+ o 1)) (ldb (byte 8 8) x)) x)
(defun %put32 (v o x)
  (dotimes (i 4) (setf (aref v (+ o i)) (ldb (byte 8 (* 8 i)) x))) x)
(defun %putbe32 (v o x)
  (dotimes (i 4) (setf (aref v (+ o i)) (ldb (byte 8 (- 24 (* 8 i))) x))) x)

(defun %ascii (v start end)
  (let ((e (or (position 0 v :start start :end end) end)))
    (map 'string #'code-char (subseq v start e))))

(defun %utf8 (v start end)
  "Bytes START..END of V as a string, UTF-8 decoded (a malformed byte as itself)."
  (with-output-to-string (o)
    (let ((i start))
      (loop while (< i end)
            do (let ((b (aref v i)))
                 (multiple-value-bind (n c)
                     (cond ((< b #x80) (values 1 b))
                           ((and (= (logand b #xE0) #xC0) (< (+ i 1) end)) (values 2 (logand b #x1F)))
                           ((and (= (logand b #xF0) #xE0) (< (+ i 2) end)) (values 3 (logand b #x0F)))
                           ((and (= (logand b #xF8) #xF0) (< (+ i 3) end)) (values 4 (logand b #x07)))
                           (t (values 1 b)))
                   (if (and (> n 1) (loop for k from 1 below n always (= (logand (aref v (+ i k)) #xC0) #x80)))
                       (progn (loop for k from 1 below n
                                    do (setq c (logior (ash c 6) (logand (aref v (+ i k)) #x3F))))
                              (write-char (code-char c) o) (incf i n))
                       (progn (write-char (code-char b) o) (incf i)))))))))

(defun %utf8-octets (string)
  (let ((out (make-array (length string) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for ch across string
          for c = (char-code ch)
          do (cond ((< c #x80) (vector-push-extend c out))
                   ((< c #x800) (vector-push-extend (logior #xC0 (ash c -6)) out)
                    (vector-push-extend (logior #x80 (logand c #x3F)) out))
                   ((< c #x10000) (vector-push-extend (logior #xE0 (ash c -12)) out)
                    (vector-push-extend (logior #x80 (logand (ash c -6) #x3F)) out)
                    (vector-push-extend (logior #x80 (logand c #x3F)) out))
                   (t (vector-push-extend (logior #xF0 (ash c -18)) out)
                      (vector-push-extend (logior #x80 (logand (ash c -12) #x3F)) out)
                      (vector-push-extend (logior #x80 (logand (ash c -6) #x3F)) out)
                      (vector-push-extend (logior #x80 (logand c #x3F)) out))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

;;; ---- the filesystem ----------------------------------------------------------------

(defstruct (fs (:constructor %make-fs))
  dev sb block-size groups blocks-per-group inodes-per-group inode-size desc-size
  first-data-block block-count inode-count compat incompat ro-compat
  gd-cache                ; group -> descriptor octets
  overlay                 ; block -> octets, the journal's replayed blocks (EQL table) or NIL
  journal                 ; :none :clean :needs-recovery
  journal-info            ; plist from the journal scan
  csum-seed
  tx                      ; while an operation runs: block -> octets it has written (EQL table)
  tx-freed                ; ... and the blocks it freed, not to be reused before it commits
  tx-freed-groups         ; ... and the groups those lie in (EQL table)
  (alloc-hints (make-hash-table))  ; group -> (FIRST-FREE . LONGEST-RUN-OR-NIL), see %alloc-blocks
  (cache (make-hash-table)))  ; block -> octets read or written (the device's, after any commit)

(defconstant +incompat-filetype+ #x2)
(defconstant +incompat-recover+ #x4)
(defconstant +incompat-journal-dev+ #x8)
(defconstant +incompat-meta-bg+ #x10)
(defconstant +incompat-extents+ #x40)
(defconstant +incompat-64bit+ #x80)
(defconstant +incompat-flex-bg+ #x200)
(defconstant +incompat-csum-seed+ #x2000)
(defconstant +incompat-inline-data+ #x8000)
(defconstant +incompat-encrypt+ #x10000)
(defconstant +compat-has-journal+ #x4)
(defconstant +compat-resize-inode+ #x10)
(defconstant +ro-compat-sparse-super+ #x1)
(defconstant +ro-compat-gdt-csum+ #x10)
(defconstant +ro-compat-bigalloc+ #x200)
(defconstant +ro-compat-metadata-csum+ #x400)

(defun ext4-block-size (fs) (fs-block-size fs))
(defun ext4-label (fs) (%ascii (fs-sb fs) 120 136))
(defun ext4-uuid (fs) (subseq (fs-sb fs) 104 120))
(defun ext4-features (fs)
  "(COMPAT INCOMPAT RO-COMPAT) bit masks."
  (list (fs-compat fs) (fs-incompat fs) (fs-ro-compat fs)))

(defun %dev-read (fs off n) (funcall (ext4-device-read (fs-dev fs)) off n))

(defvar *ext4-cache-blocks* 4096 "Blocks a filesystem keeps read (it starts over when full).")

(defun %read-block (fs b)
  "Block B's octets (fresh): what the running operation wrote there, else the journal's
   copy where a replay overlay has one, else the device's."
  (let ((o (or (and (fs-tx fs) (gethash b (fs-tx fs)))
               (and (fs-overlay fs) (gethash b (fs-overlay fs)))
               (gethash b (fs-cache fs)))))
    (if o
        (copy-seq o)
        (let ((v (%dev-read fs (* b (fs-block-size fs)) (fs-block-size fs))))
          (when (>= (hash-table-count (fs-cache fs)) *ext4-cache-blocks*) (clrhash (fs-cache fs)))
          (setf (gethash b (fs-cache fs)) (copy-seq v))
          v))))

(defun ext4-open (source)
  "Open the ext2/3/4 filesystem in SOURCE: an octet vector holding the partition, or
   an EXT4-DEVICE.  A journal that needs recovery is replayed into memory (see the
   header); the device is not written."
  (let* ((dev (if (ext4-device-p source) source (%vector-device source)))
         (sb (funcall (ext4-device-read dev) 1024 1024)))
    (unless (= (%u16 sb 56) #xEF53) (error "ext4: no ext2/3/4 superblock (magic ~x)" (%u16 sb 56)))
    (let* ((log (%u32 sb 24))
           (bs (ash 1024 log))
           (incompat (%u32 sb 96)) (ro (%u32 sb 100))
           (b64 (logtest incompat +incompat-64bit+))
           (blocks (+ (%u32 sb 4) (if b64 (ash (%u32 sb #x150) 32) 0)))
           (bpg (%u32 sb 32))
           (fdb (%u32 sb 20))
           (groups (ceiling (- blocks fdb) bpg))
           (fs (%make-fs :dev dev :sb sb :block-size bs :groups groups :blocks-per-group bpg
                         :inodes-per-group (%u32 sb 40)
                         :inode-size (if (zerop (%u32 sb 76)) 128 (%u16 sb 88))
                         :desc-size (if b64 (max 32 (%u16 sb #xFE)) 32)
                         :first-data-block fdb :block-count blocks :inode-count (%u32 sb 0)
                         :compat (%u32 sb 92) :incompat incompat :ro-compat ro
                         :gd-cache (make-hash-table) :journal :none)))
      (when (logtest incompat +incompat-encrypt+) (warn "ext4: encrypted directories are not supported"))
      (when (logtest ro +ro-compat-bigalloc+) (error "ext4: bigalloc is not supported"))
      (setf (fs-csum-seed fs)
            (if (logtest incompat +incompat-csum-seed+)
                (%u32 sb #x270)
                (ext4-crc32c (subseq sb 104 120))))
      (%journal-open fs)
      fs)))

;;; ---- crc32c (Castagnoli), as ext4 and jbd2 use it: seeded, no final inversion -----

(defvar *crc32c-table*
  (let ((tab (make-array 256)))
    (dotimes (i 256 tab)
      (let ((c i))
        (dotimes (k 8) (setq c (if (logbitp 0 c) (logxor (ash c -1) #x82F63B78) (ash c -1))))
        (setf (aref tab i) c)))))

(defun ext4-crc32c (octets &optional (crc #xFFFFFFFF) (start 0) (end (length octets)))
  "The CRC32C register after OCTETS[START..END), from CRC: ext4's checksum
   (ext4_chksum), which neither inverts at the end nor the seed it is given."
  (let ((tab *crc32c-table*))
    (loop for i from start below end
          do (setq crc (logxor (aref tab (logand (logxor crc (aref octets i)) #xFF)) (ash crc -8))))
    crc))

(defun %crc32c-u32 (x crc)
  (let ((v (%octets 4))) (%put32 v 0 x) (ext4-crc32c v crc)))

;;; ---- group descriptors and inodes ----------------------------------------------------

(defun %gdt-block (fs) (+ (fs-first-data-block fs) 1))

(defun %gd-location (fs g)
  "(BLOCK . OFFSET) of group G's descriptor (meta_bg aside: the classic table)."
  (when (logtest (fs-incompat fs) +incompat-meta-bg+)
    (let* ((per (floor (fs-block-size fs) (fs-desc-size fs)))
           (first-meta (%u32 (fs-sb fs) #x104)))
      (when (>= (floor g per) first-meta)
        (let* ((mbg (floor g per)) (gg (* mbg per))
               (blk (+ (%group-first-block fs gg) (if (%group-has-super-p fs gg) 1 0))))
          (return-from %gd-location (cons blk (* (mod g per) (fs-desc-size fs))))))))
  (let ((byte (* g (fs-desc-size fs))))
    (cons (+ (%gdt-block fs) (floor byte (fs-block-size fs))) (mod byte (fs-block-size fs)))))

(defun %gd (fs g)
  "Group G's descriptor octets (DESC-SIZE of them)."
  (or (gethash g (fs-gd-cache fs))
      (setf (gethash g (fs-gd-cache fs))
            (destructuring-bind (blk . off) (%gd-location fs g)
              (subseq (%read-block fs blk) off (+ off (fs-desc-size fs)))))))

(defun %gd-field (fs gd lo-off hi-off width)
  (let ((lo (if (= width 32) (%u32 gd lo-off) (%u16 gd lo-off))))
    (if (and hi-off (>= (fs-desc-size fs) 64))
        (logior lo (ash (if (= width 32) (%u32 gd hi-off) (%u16 gd hi-off)) width))
        lo)))

(defun %gd-inode-table (fs g) (%gd-field fs (%gd fs g) #x8 #x28 32))
(defun %gd-block-bitmap (fs g) (%gd-field fs (%gd fs g) #x0 #x20 32))
(defun %gd-inode-bitmap (fs g) (%gd-field fs (%gd fs g) #x4 #x24 32))

(defun %group-first-block (fs g) (+ (fs-first-data-block fs) (* g (fs-blocks-per-group fs))))

(defun %power-of-p (n base)
  (loop while (and (> n 1) (zerop (mod n base))) do (setq n (floor n base)))
  (= n 1))

(defun %group-has-super-p (fs g)
  "Does group G hold a copy of the superblock and descriptors (sparse_super)?"
  (or (not (logtest (fs-ro-compat fs) +ro-compat-sparse-super+))
      (<= g 1) (%power-of-p g 3) (%power-of-p g 5) (%power-of-p g 7)))

(defun %inode-location (fs ino)
  "(BLOCK . OFFSET) of inode INO."
  (let* ((g (floor (1- ino) (fs-inodes-per-group fs)))
         (idx (mod (1- ino) (fs-inodes-per-group fs)))
         (byte (* idx (fs-inode-size fs))))
    (cons (+ (%gd-inode-table fs g) (floor byte (fs-block-size fs))) (mod byte (fs-block-size fs)))))

(defun %inode (fs ino)
  "Inode INO's octets (INODE-SIZE of them)."
  (unless (<= 1 ino (fs-inode-count fs)) (error "ext4: no inode ~d" ino))
  (destructuring-bind (blk . off) (%inode-location fs ino)
    (subseq (%read-block fs blk) off (+ off (fs-inode-size fs)))))

(defun %inode-size (fs in)
  (declare (ignore fs))
  (logior (%u32 in 4) (ash (%u32 in #x6C) 32)))

(defun %inode-type (in)
  (case (logand (%u16 in 0) #xF000)
    (#x8000 :file) (#x4000 :directory) (#xA000 :symlink) (#x2000 :char)
    (#x6000 :block) (#x1000 :fifo) (#xC000 :socket) (t :unknown)))

(defun %inode-flags (in) (%u32 in #x20))
(defconstant +flag-index+ #x1000)
(defconstant +flag-extents+ #x80000)
(defconstant +flag-inline-data+ #x10000000)

;;; ---- a file's blocks --------------------------------------------------------------------

(defun %extent-node-runs (fs node depth acc)
  "Push (LOGICAL PHYSICAL LENGTH UNINIT) for every leaf extent under NODE (octets
   starting at an extent header)."
  (unless (= (%u16 node 0) #xF30A) (error "ext4: a bad extent header (magic ~x)" (%u16 node 0)))
  (let ((n (%u16 node 2)) (d (%u16 node 6)))
    (declare (ignorable depth))
    (dotimes (i n acc)
      (let ((o (+ 12 (* 12 i))))
        (if (zerop d)
            (let ((len (%u16 node (+ o 4))))
              (push (list (%u32 node o)
                          (logior (%u32 node (+ o 8)) (ash (%u16 node (+ o 6)) 32))
                          (if (> len 32768) (- len 32768) len)
                          (> len 32768))
                    acc))
            (setq acc (%extent-node-runs fs (%read-block fs (logior (%u32 node (+ o 4)) (ash (%u16 node (+ o 8)) 32)))
                                         (1- d) acc)))))))

(defun %blockmap-runs (fs in)
  "Runs (LOGICAL PHYSICAL 1 NIL) of an inode with the old block map (direct,
   indirect, double, triple)."
  (let* ((bs (fs-block-size fs)) (per (floor bs 4)) (acc nil) (logical 0)
         (nblocks (ceiling (%inode-size fs in) bs)))
    (labels ((leaf (b) (when (< logical nblocks)
                         (unless (zerop b) (push (list logical b 1 nil) acc))
                         (incf logical)))
             (skip (n) (incf logical n))
             (walk (b level)
               (if (zerop b)
                   (skip (expt per (1+ level)))
                   (let ((blk (%read-block fs b)))
                     (dotimes (i per)
                       (when (>= logical nblocks) (return))
                       (let ((c (%u32 blk (* 4 i))))
                         (if (zerop level) (leaf c) (walk c (1- level)))))))))
      (dotimes (i 12) (leaf (%u32 in (+ #x28 (* 4 i)))))
      (when (< logical nblocks) (walk (%u32 in (+ #x28 48)) 0))
      (when (< logical nblocks) (walk (%u32 in (+ #x28 52)) 1))
      (when (< logical nblocks) (walk (%u32 in (+ #x28 56)) 2)))
    (nreverse acc)))

(defun %inode-runs (fs in)
  "The inode's data as runs (LOGICAL PHYSICAL LENGTH UNINIT), by logical block."
  (sort (if (logtest (%inode-flags in) +flag-extents+)
            (%extent-node-runs fs (subseq in #x28 (+ #x28 60)) nil nil)
            (%blockmap-runs fs in))
        #'< :key #'first))

(defun %inode-data (fs in)
  "An inode's contents, its size of them: holes and unwritten extents read as zeros."
  (let* ((size (%inode-size fs in)) (out (%octets size)) (bs (fs-block-size fs)))
    (cond
      ((logtest (%inode-flags in) +flag-inline-data+)
       ;; the first 60 bytes in i_block, the rest in the "system.data" xattr
       (replace out in :start2 #x28 :end2 (+ #x28 (min 60 size)))
       (when (> size 60)
         (let ((more (%inline-xattr fs in)))
           (when more (replace out more :start1 60)))))
      (t
       (dolist (r (%inode-runs fs in))
         (destructuring-bind (lb pb len uninit) r
           (unless uninit
             (dotimes (k len)
               (let ((start (* (+ lb k) bs)))
                 (when (< start size)
                   (replace out (%read-block fs (+ pb k)) :start1 start :end1 (min size (+ start bs)))))))))))
    out))

(defun %inline-xattr (fs in)
  "The value of the in-inode xattr system.data (inline data past 60 bytes), or NIL."
  (declare (ignore fs))
  (let* ((extra (if (> (length in) 128) (%u16 in #x80) 0))
         (base (+ 128 extra)))
    (when (and (> (length in) (+ base 4)) (= (%u32 in base) #xEA020000))
      (let ((o (+ base 4)))
        (loop while (< (+ o 16) (length in))
              do (let ((nlen (%u8 in o)) (idx (%u8 in (+ o 1)))
                       (voff (%u16 in (+ o 2))) (vsize (%u32 in (+ o 8))))
                   (when (and (zerop nlen) (zerop idx)) (return nil))
                   (when (and (= idx 7) (= nlen 4) (string= (%ascii in (+ o 16) (+ o 20)) "data"))
                     (return (subseq in (+ base 4 voff) (+ base 4 voff vsize))))
                   (incf o (* 4 (ceiling (+ 16 nlen) 4)))))))))

;;; ---- directories -------------------------------------------------------------------------

(defun %dirent-type (code)
  (case code (1 :file) (2 :directory) (3 :char) (4 :block) (5 :fifo) (6 :socket) (7 :symlink) (t :unknown)))

(defun %parse-dir-block (blk start end acc)
  "Push (NAME TYPE INODE) for the live entries of a linear directory block."
  (let ((o start))
    (loop while (< (+ o 8) end)
          do (let ((ino (%u32 blk o)) (rec (%u16 blk (+ o 4))) (nl (%u8 blk (+ o 6))) (ft (%u8 blk (+ o 7))))
               (when (or (< rec 8) (> (+ o rec) end)) (return))
               (when (and (plusp ino) (plusp nl) (/= ft #xDE))
                 (push (list (%utf8 blk (+ o 8) (+ o 8 nl)) (%dirent-type ft) ino) acc))
               (incf o rec)))
    acc))

(defun %directory-entries (fs ino)
  "Every live entry of directory inode INO, \".\" and \"..\" included."
  (let* ((in (%inode fs ino)) (acc nil))
    (unless (eq (%inode-type in) :directory) (return-from %directory-entries nil))
    (if (logtest (%inode-flags in) +flag-inline-data+)
        ;; inline: 4 bytes of parent inode, then entries; the xattr part continues them
        (let ((data (%inode-data fs in)))
          (push (list ".." :directory (%u32 data 0)) acc)
          (setq acc (%parse-dir-block data 4 (min 60 (length data)) acc))
          (when (> (length data) 60) (setq acc (%parse-dir-block data 60 (length data) acc))))
        (let ((bs (fs-block-size fs)) (size (%inode-size fs in)))
          (dolist (r (%inode-runs fs in))
            (destructuring-bind (lb pb len uninit) r
              (unless uninit
                (dotimes (k len)
                  (when (< (* (+ lb k) bs) size)
                    ;; an htree's index blocks hold one empty entry spanning the
                    ;; block, so reading every block linearly gives the leaves' entries
                    (setq acc (%parse-dir-block (%read-block fs (+ pb k)) 0 bs acc)))))))))
    (nreverse acc)))

(defun ext4-directory (fs path)
  "((NAME TYPE INODE) ...) of the directory at PATH, \".\" and \"..\" left out; NIL
   if PATH is not a directory."
  (let ((ino (ext4-lookup fs path)))
    (when (and ino (eq (%inode-type (%inode fs ino)) :directory))
      (remove-if (lambda (e) (member (first e) '("." "..") :test #'string=))
                 (%directory-entries fs ino)))))

;;; ---- paths --------------------------------------------------------------------------

(defun %split-path (path)
  (let ((parts nil) (start 0))
    (loop for i from 0 to (length path)
          do (when (or (= i (length path)) (char= (char path i) #\/))
               (when (> i start) (push (subseq path start i) parts))
               (setq start (1+ i))))
    (nreverse parts)))

(defun %symlink-target (fs in)
  (let ((size (%inode-size fs in)))
    (if (and (< size 60) (not (logtest (%inode-flags in) +flag-extents+))
             (not (logtest (%inode-flags in) +flag-inline-data+))
             ;; a fast symlink has no data blocks (i_blocks, less any xattr block)
             (zerop (- (%u32 in #x1C) (if (zerop (%u32 in #x68)) 0 (floor (fs-block-size fs) 512)))))
        (%utf8 in #x28 (+ #x28 size))
        (let ((d (%inode-data fs in))) (%utf8 d 0 (length d))))))

(defun %resolve (fs path &key (follow-last t))
  "The inode number PATH names, or NIL."
  (let ((stack (%split-path path)) (dirs (list 2)) (hops 0))
    ;; DIRS: the directories walked, innermost first (for "..")
    (loop
      (when (null stack) (return (first dirs)))
      (let* ((name (pop stack))
             (cur (first dirs)))
        (cond
          ((string= name ".") nil)
          ((string= name "..") (when (rest dirs) (pop dirs)))
          (t
           (let ((e (find name (%directory-entries fs cur) :key #'first :test #'string=)))
             (unless e (return nil))
             (let* ((ino (third e)) (in (%inode fs ino)))
               (if (and (eq (%inode-type in) :symlink) (or stack follow-last))
                   (progn
                     (when (> (incf hops) 40) (error "ext4: too many symlinks in ~a" path))
                     (let ((target (%symlink-target fs in)))
                       (setq stack (append (%split-path target) stack))
                       (when (and (plusp (length target)) (char= (char target 0) #\/))
                         (setq dirs (list 2)))))
                   (if stack
                       (if (eq (%inode-type in) :directory) (push ino dirs) (return nil))
                       (return ino)))))))))))

(defun ext4-lookup (fs path)
  "The inode number at PATH (symlinks followed), or NIL."
  (%resolve fs path))

(defun ext4-stat (fs path &key (follow t))
  "A plist describing PATH, or NIL: :inode :type :mode :size :links :uid :gid :atime
   :ctime :mtime :flags."
  (let ((ino (%resolve fs path :follow-last follow)))
    (when ino
      (let ((in (%inode fs ino)))
        (list :inode ino :type (%inode-type in) :mode (logand (%u16 in 0) #o7777)
              :size (%inode-size fs in) :links (%u16 in #x1A)
              :uid (logior (%u16 in 2) (ash (%u16 in #x78) 16))
              :gid (logior (%u16 in #x18) (ash (%u16 in #x7A) 16))
              :atime (%u32 in 8) :ctime (%u32 in #xC) :mtime (%u32 in #x10)
              :flags (%inode-flags in))))))

(defun ext4-read-file (fs path)
  "The contents of the regular file at PATH (symlinks followed), or NIL."
  (let ((ino (ext4-lookup fs path)))
    (when ino
      (let ((in (%inode fs ino)))
        (when (eq (%inode-type in) :file) (%inode-data fs in))))))

(defun %plain-blocks-p (fs b n)
  "Whether blocks B .. B+N-1 are the device's: none waiting in an operation or a journal's overlay."
  (flet ((none (table) (or (null table) (zerop (hash-table-count table))
                           (loop for k from b below (+ b n) never (gethash k table)))))
    (and (none (fs-tx fs)) (none (fs-overlay fs)))))

(defun %inode-range (fs in pos n &optional (runs (%inode-runs fs in)))
  "N bytes of an inode's contents from byte POS on, fewer where it ends.  Neighbouring blocks are one
   read of the device, not kept in the block cache."
  (let* ((size (%inode-size fs in)) (end (min size (+ pos n))) (bs (fs-block-size fs)))
    (cond
      ((>= pos end) (%octets 0))
      ((logtest (%inode-flags in) +flag-inline-data+) (subseq (%inode-data fs in) pos end))
      (t
       (let ((out (%octets (- end pos))))
         (dolist (r runs out)
           (destructuring-bind (lb pb len uninit) r
             (let ((from (max pos (* lb bs))) (to (min end (* (+ lb len) bs))))
               (when (and (< from to) (not uninit))
                 (let ((b (+ pb (- (floor from bs) lb))) (blocks (- (ceiling to bs) (floor from bs))))
                   (if (%plain-blocks-p fs b blocks)
                       (replace out (%dev-read fs (+ (* b bs) (mod from bs)) (- to from)) :start1 (- from pos))
                       (dotimes (k blocks)
                         (let* ((base (* (+ (floor from bs) k) bs)) (a (max from base)) (z (min to (+ base bs))))
                           (replace out (%read-block fs (+ b k)) :start1 (- a pos) :start2 (- a base) :end2 (- z base)))))))))))))))

(defun ext4-read-range (fs path pos n)
  "N bytes of the regular file at PATH from byte POS on (symlinks followed), fewer where the file ends;
   or NIL.  What a file larger than memory is read by."
  (let ((ino (ext4-lookup fs path)))
    (when ino
      (let ((in (%inode fs ino)))
        (when (eq (%inode-type in) :file) (%inode-range fs in pos n))))))

(defun ext4-read-link (fs path)
  "The target of the symlink at PATH, or NIL."
  (let ((ino (%resolve fs path :follow-last nil)))
    (when ino
      (let ((in (%inode fs ino)))
        (when (eq (%inode-type in) :symlink) (%symlink-target fs in))))))

;;; ---- the journal (jbd2) ------------------------------------------------------------------
;;;
;;; The journal is inode 8 (s_journal_inum), a circular log from s_first to s_maxlen.  A
;;; transaction is descriptor blocks (each naming the filesystem blocks whose new contents
;;; follow it), revoke blocks, then a commit block, all stamped with its sequence number.
;;; s_start = 0: nothing to replay.  Recovery, as the kernel's: find the last transaction
;;; with a commit (SCAN), gather the revokes (a block revoked in transaction R is not
;;; replayed from any transaction up to R), and write each remaining block's LAST copy.

(defconstant +jbd2-magic+ #xC03B3998)
(defconstant +jbd2-feature-revoke+ #x1)
(defconstant +jbd2-feature-64bit+ #x2)
(defconstant +jbd2-feature-csum-v2+ #x8)
(defconstant +jbd2-feature-csum-v3+ #x10)
(defconstant +jbd2-feature-fast-commit+ #x20)

(defun ext4-journal-state (fs) (fs-journal fs))

(defun %journal-open (fs)
  "Scan the journal; where it needs recovery, build the overlay."
  (let ((jino (%u32 (fs-sb fs) 224)))
    (when (and (logtest (fs-compat fs) +compat-has-journal+) (plusp jino)
               (not (logtest (fs-incompat fs) +incompat-journal-dev+)))
      (let* ((in (%inode fs jino))
             (runs (%inode-runs fs in))
             (jmap (lambda (jb)
                     (dolist (r runs (error "ext4: journal block ~d is not mapped" jb))
                       (destructuring-bind (lb pb len u) r
                         (declare (ignore u))
                         (when (and (<= lb jb) (< jb (+ lb len))) (return (+ pb (- jb lb))))))))
             (jsb (%dev-read fs (* (funcall jmap 0) (fs-block-size fs)) (fs-block-size fs))))
        (unless (= (%be32 jsb 0) +jbd2-magic+) (error "ext4: the journal has no jbd2 superblock"))
        (let ((start (%be32 jsb #x1C)))
          (setf (fs-journal fs) (if (zerop start) :clean :needs-recovery))
          (when (and (zerop start) (logtest (fs-incompat fs) +incompat-recover+))
            ;; an empty journal, RECOVER still set (stopped between emptying the journal and
            ;; clearing the flag): recovery has nothing to replay, but is still owed
            (setf (fs-journal fs) :needs-recovery (fs-overlay fs) (make-hash-table)
                  (fs-journal-info fs) (list :next-sequence (%be32 jsb #x18))))
          (when (and (plusp start) (logtest (fs-incompat fs) +incompat-recover+))
            (%journal-scan fs jsb jmap))
          (when (and (plusp start) (not (logtest (fs-incompat fs) +incompat-recover+)))
            ;; s_start set without RECOVER: the filesystem is mounted (or was, by
            ;; something that left it so).  The mount owns the journal.
            (setf (fs-journal fs) :in-use)))))))

(defun %journal-scan (fs jsb jmap)
  (let* ((bs (%be32 jsb #xC)) (maxlen (%be32 jsb #x10)) (first (%be32 jsb #x14))
         (seq (%be32 jsb #x18)) (start (%be32 jsb #x1C))
         (v2 (>= (%be32 jsb 4) 4))
         (incompat (if v2 (%be32 jsb #x28) 0))
         (b64 (logtest incompat +jbd2-feature-64bit+))
         (v3 (logtest incompat +jbd2-feature-csum-v3+))
         (v2c (logtest incompat +jbd2-feature-csum-v2+))
         (tag-bytes (cond (v3 16) (t (+ 8 (if b64 4 0)))))
         (desc-tail (if (or v2c v3) 4 0))
         (revoked (make-hash-table))          ; fs block -> highest revoking sequence
         (copies nil)                         ; (FS-BLOCK SEQ JOURNAL-BLOCK ESCAPED) in log order
         (pos start) (nseen 0) (last-committed nil))
    (unless (= bs (fs-block-size fs)) (error "ext4: journal block size ~d is not the filesystem's" bs))
    (labels ((next (p) (let ((n (1+ p))) (if (>= n maxlen) first n)))
             (jread (p) (%dev-read fs (* (funcall jmap p) bs) bs)))
      ;; one pass: a transaction's blocks count only once its commit is seen
      (let ((pending nil) (pending-revokes nil))
        (loop
          (when (> (incf nseen) maxlen) (return))
          (let ((blk (jread pos)))
            (unless (and (= (%be32 blk 0) +jbd2-magic+) (= (%be32 blk 8) seq)) (return))
            (case (%be32 blk 4)
              (1 ; descriptor
               (let ((o 12) (p pos))
                 (loop
                   (when (> (+ o tag-bytes) (- bs desc-tail)) (return))
                   (let* ((lo (%be32 blk o))
                          (flags (if v3 (%be32 blk (+ o 4)) (logior (ash (aref blk (+ o 6)) 8) (aref blk (+ o 7)))))
                          (hi (cond (v3 (%be32 blk (+ o 8))) (b64 (%be32 blk (+ o 8))) (t 0)))
                          (fsb (logior lo (ash (if b64 hi 0) 32))))
                     (setq p (next p))
                     (push (list fsb seq p (logtest flags 1)) pending)
                     (incf o tag-bytes)
                     (unless (logtest flags 2) (incf o 16)) ; a UUID follows unless SAME_UUID
                     (when (logtest flags 8) (return))))    ; LAST_TAG
                 (setq pos p)))
              (2 ; commit
               (setq copies (append copies (nreverse pending)) pending nil)
               (dolist (r pending-revokes) (setf (gethash (car r) revoked) (max (cdr r) (gethash (car r) revoked -1))))
               (setq pending-revokes nil)
               (setq last-committed seq)
               (setq seq (logand (1+ seq) #xFFFFFFFF)))
              (5 ; revoke
               (let ((count (%be32 blk 12)) (w (if b64 8 4)))
                 (loop for o from 16 below (min count (- bs desc-tail)) by w
                       do (push (cons (if b64 (logior (ash (%be32 blk o) 32) (%be32 blk (+ o 4))) (%be32 blk o)) seq)
                                pending-revokes))))
              (t (return))))
          (setq pos (next pos)))))
    (let ((overlay (make-hash-table)) (applied 0))
      (dolist (c copies)
        (destructuring-bind (fsb tseq jb escaped) c
          (unless (>= (gethash fsb revoked -1) tseq)
            (let ((data (%dev-read fs (* (funcall jmap jb) bs) bs)))
              (when escaped (%putbe32 data 0 +jbd2-magic+))
              (setf (gethash fsb overlay) data)
              (incf applied)))))
      (setf (fs-overlay fs) overlay
            (fs-journal-info fs) (list :transactions (if last-committed (- (1+ last-committed) (%be32 jsb #x18)) 0)
                                       :blocks (hash-table-count overlay) :copies applied
                                       :next-sequence seq :jsb-block (funcall jmap 0)))
      ;; the overlay changes what the descriptors say; drop any cached
      (clrhash (fs-gd-cache fs))
      ;; the superblock itself may be in the journal (block 0 holds it on 4 KB filesystems)
      (let* ((sbblk (floor 1024 (fs-block-size fs))) (o (gethash sbblk overlay)))
        (when o (setf (fs-sb fs) (subseq o (- 1024 (* sbblk (fs-block-size fs))) (+ (- 1024 (* sbblk (fs-block-size fs))) 1024))))))))
