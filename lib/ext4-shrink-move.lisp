;;;; lib/ext4-shrink-move.lisp -- shrinking ext4 past data: moving what is in the way.
;;;;
;;;;   (ext4-shrink fs new-block-count :move t)
;;;;   (ext4-shrink-plan fs new-block-count :move t)  -> what it would move, or :refused
;;;;   (ext4-largest-shrink fs :move t)               -> the smallest size it can reach
;;;;
;;;; Offline, as resize2fs -M is.  Everything past the new end is brought inside it:
;;;;   1. the journal, when it lies past the end: new blocks (zeroed, its superblock
;;;;      copied), the inode and the superblock's copy of its map pointed at them --
;;;;      written in place, the journal being what is moving;
;;;;   2. every file's and directory's blocks past the end (and extent-tree blocks, and
;;;;      extended-attribute blocks): copied to blocks inside, the extent tree rebuilt;
;;;;   3. every inode numbered past the new end: a free inode inside takes it -- the inode,
;;;;      every directory entry naming it (\".\" and \"..\" included), and every checksum seeded
;;;;      with its number (its own, its extent blocks', a directory's blocks');
;;;;   4. the groups past the end dropped, as without :MOVE, with a smaller descriptor
;;;;      table if that comes of it (the resize inode dropped then: see %DROP-GROUPS).
;;;; Steps 2 and 3 are transactions of a batch of files or inodes each, through the
;;;; journal: data is copied before the metadata that names it commits, and nothing is
;;;; freed before then, so the filesystem is whole at every commit.  Step 4 is not
;;;; journalled (as without :MOVE): its writes are the superblocks and descriptors.
;;;; Refused: block-mapped (ext3-style) files with blocks past the end, inline-data
;;;; directories being renumbered, bigalloc, meta_bg, quota and other special inodes past
;;;; group 0, and too little room.

(in-package #:fs-ext4)

(defvar *shrink-batch-blocks* 2000 "Metadata blocks a transaction gathers before it commits.")
(defvar *shrink-progress* nil "A function of (STEP DONE TOTAL), called as the shrink goes.")

(defun %progress (step done total) (when *shrink-progress* (funcall *shrink-progress* step done total)))

;;; ---- the scan ----------------------------------------------------------------------------

(defun %each-inode (fs fn)
  "FN of (INO IN) for every inode in use."
  (let* ((ipg (fs-inodes-per-group fs)) (isz (fs-inode-size fs)) (bs (fs-block-size fs)))
    (dotimes (g (fs-groups fs))
      (let ((gd (%gd fs g)))
        (unless (and (%uninit-bg-p fs) (logtest (%u16 gd #x12) +bg-inode-uninit+))
          (let* ((limit (if (%uninit-bg-p fs) (- ipg (%gd-itable-unused fs gd)) ipg))
                 (bm (%read-block fs (%gd-inode-bitmap fs g)))
                 (table (%gd-inode-table fs g))
                 (blk nil) (blk-no -1))
            (dotimes (i limit)
              (when (%bit bm i)
                (let ((b (+ table (floor (* i isz) bs))) (off (mod (* i isz) bs)))
                  (unless (= b blk-no)
                    (setq blk (%dev-read fs (* b bs) bs) blk-no b))
                  (let ((in (subseq blk off (+ off isz))) (ino (+ (* g ipg) i 1)))
                    (when (or (< ino (%first-ino fs)) (and (plusp (%u16 in 0)) (plusp (%u16 in #x1A))))
                      (funcall fn ino in))))))))))))

(defun %first-ino (fs) (if (zerop (%u32 (fs-sb fs) 76)) 11 (%u32 (fs-sb fs) 84)))

(defun %xattr-block (in) (logior (%u32 in #x68) (ash (%u16 in #x76) 32)))

(defstruct (shrink-scan (:conc-name ss-))
  (owned nil)                         ; ((START . LENGTH) ...) every block an inode holds
  (movers nil)                        ; inodes with a block (data, tree, xattr) past the cut
  (renumber nil)                      ; inodes numbered past the cut
  (xattr (make-hash-table))           ; xattr block past the cut -> inodes naming it
  (dirs nil)                          ; every directory inode
  (all nil)                           ; every inode in use
  (inodes 0) (cut 0))

(defun %scan-for-shrink (fs cut-block cut-ino)
  "What a shrink to CUT-BLOCK blocks and CUT-INO inodes has to move."
  (let ((s (make-shrink-scan :cut cut-block)) (n 0))
    (%each-inode
     fs (lambda (ino in)
          (incf n)
          (push ino (ss-all s))
          (when (zerop (mod n 20000)) (%progress :scan n nil))
          (let* ((type (%inode-type in))
                 (runs (and (/= ino 7) (%inode-all-blocks fs in)))
                 (xb (%xattr-block in))
                 (past (or (some (lambda (r) (> (+ (car r) (cdr r)) cut-block)) runs)
                           (>= xb cut-block))))
            (when (eq type :directory) (push ino (ss-dirs s)))
            (dolist (r runs) (push r (ss-owned s)))
            (when (plusp xb)
              (push (cons xb 1) (ss-owned s))
              (when (>= xb cut-block) (push ino (gethash xb (ss-xattr s)))))
            (when past
              (when (and (some (lambda (r) (> (+ (car r) (cdr r)) cut-block)) runs)
                         (not (logtest (%inode-flags in) +flag-extents+)))
                (error "ext4: inode ~d has a block map with blocks past the cut (not movable here)" ino))
              (push ino (ss-movers s)))
            (when (> ino cut-ino)
              (when (and (eq type :directory) (logtest (%inode-flags in) +flag-inline-data+))
                (error "ext4: directory inode ~d has inline data and would have to be renumbered" ino))
              (when (< ino (%first-ino fs)) (error "ext4: reserved inode ~d is past the cut" ino))
              (push ino (ss-renumber s))))))
    (setf (ss-inodes s) n
          (ss-movers s) (nreverse (ss-movers s)) (ss-renumber s) (nreverse (ss-renumber s)))
    s))

(defun %blocks-past (runs cut)
  (loop for (start . len) in runs sum (max 0 (- (+ start len) (max start cut)))))

;;; ---- the plan ----------------------------------------------------------------------------

(defun %move-plan (fs new-block-count &optional scan)
  "The plist EXT4-SHRINK-PLAN returns with :MOVE, and the scan."
  (let* ((bpg (fs-blocks-per-group fs)) (fdb (fs-first-data-block fs)) (ipg (fs-inodes-per-group fs))
         (new-groups (floor (- new-block-count fdb) bpg)))
    (flet ((no (fmt &rest args) (return-from %move-plan (values (list :refused (apply #'format nil fmt args)) scan))))
      (unless (= new-block-count (+ fdb (* new-groups bpg)))
        (no "~d is not on a group boundary (groups are ~d blocks from ~d)" new-block-count bpg fdb))
      (unless (< 1 new-groups (fs-groups fs)) (no "~d groups: nothing to drop, or too few left" new-groups))
      (when (logtest (fs-incompat fs) +incompat-meta-bg+) (no "meta_bg is not supported"))
      (when (member (fs-journal fs) '(:needs-recovery :in-use)) (no "the journal is ~(~a~)" (fs-journal fs)))
      (when (plusp (%u32 (fs-sb fs) #xE8)) (no "inodes are on the orphan list (mount and unmount, or e2fsck, first)"))
      (let* ((scan (or scan (%scan-for-shrink fs new-block-count (* new-groups ipg))))
             (to-move (%blocks-past (ss-owned scan) new-block-count))
             (kept-free (loop for g below new-groups sum (%gd-free-blocks fs (%gd fs g))))
             (kept-free-inodes (loop for g below new-groups sum (%gd-free-inodes fs (%gd fs g))))
             ;; rebuilt extent trees, and room left over
             (slack (+ 64 (ceiling to-move 100) (length (ss-movers scan)))))
        (when (> (+ to-move slack) kept-free)
          (no "~d blocks to move, ~d free inside the new size" to-move kept-free))
        (when (> (length (ss-renumber scan)) kept-free-inodes)
          (no "~d inodes to renumber, ~d free inside the new size" (length (ss-renumber scan)) kept-free-inodes))
        (values (list :groups (fs-groups fs) new-groups :blocks (fs-block-count fs) new-block-count
                      :move-blocks to-move :move-files (length (ss-movers scan))
                      :renumber (length (ss-renumber scan))
                      :journal-moves (%journal-past-p fs new-block-count)
                      :free-after (- kept-free to-move)
                      :bytes-freed (* (- (fs-block-count fs) new-block-count) (fs-block-size fs)))
                scan)))))

(defun %journal-past-p (fs cut)
  (let ((j (%u32 (fs-sb fs) 224)))
    (and (plusp j) (logtest (fs-compat fs) +compat-has-journal+)
         (some (lambda (r) (> (+ (second r) (third r)) cut)) (%inode-runs fs (%inode fs j))))))

(defun %largest-shrink-moving (fs)
  "The smallest whole-group size the used blocks and inodes fit (with the plan's slack)."
  (let* ((bpg (fs-blocks-per-group fs)) (fdb (fs-first-data-block fs))
         (scan (%scan-for-shrink fs (fs-block-count fs) (fs-inode-count fs)))
         (lo 2) (hi (fs-groups fs)))
    ;; the plan is monotone in the group count: binary search for the fewest that pass
    (loop while (< lo hi)
          do (let* ((mid (floor (+ lo hi) 2)) (nb (+ fdb (* mid bpg))))
               (if (eq (first (%move-plan-quick fs nb scan)) :refused) (setq lo (1+ mid)) (setq hi mid))))
    (+ fdb (* lo bpg))))

(defun %move-plan-quick (fs nb scan)
  "%MOVE-PLAN from one full scan (the renumber count worked out from it)."
  (let* ((ipg (fs-inodes-per-group fs)) (ng (floor (- nb (fs-first-data-block fs)) (fs-blocks-per-group fs)))
         (cut-ino (* ng ipg))
         (s (make-shrink-scan :owned (ss-owned scan) :movers nil
                              :renumber (remove-if-not (lambda (i) (> i cut-ino)) (ss-all scan))
                              :dirs (ss-dirs scan) :cut nb)))
    (%move-plan fs nb s)))


;;; ---- 1. the journal --------------------------------------------------------------------------

(defun %move-journal (fs)
  "Inode 8's blocks to new ones inside the cut (zeroed; the journal superblock copied), as one
   transaction committed through the old journal.  Its checkpoint writes inode 8's block last:
   until that lands, recovery finds the old journal and replays the whole move; after, inode 8
   names the new journal, empty, and every other block of the move is home."
  (let* ((bs (fs-block-size fs)) (jino (%u32 (fs-sb fs) 224))
         (old-in (%inode fs jino)) (runs (%inode-runs fs old-in))
         (n (reduce #'+ runs :key #'third))
         (jsb (%dev-read fs (* (second (first runs)) bs) bs))
         (*tx-geometry* (%journal-geometry fs))
         (*checkpoint-last* (car (%inode-location fs jino))))
    (%with-tx (fs)
      (let ((in (%inode fs jino)) (fresh (%alloc-blocks fs n 0))
            (z (%octets (* bs 256))) (lb 0) (new nil))
        ;; the new journal's blocks: written like file data, before the commit
        (dolist (r fresh)
          (loop for b from (car r) below (+ (car r) (cdr r)) by 256
                do (%dev-write fs (* b bs) (if (<= (+ b 256) (+ (car r) (cdr r))) z (%octets (* bs (- (+ (car r) (cdr r)) b))))))
          (push (list lb (car r) (cdr r) nil) new) (incf lb (cdr r)))
        (%dev-write fs (* (car (first fresh)) bs) jsb)
        (%set-extents fs jino in (nreverse new))   ; frees the old tree blocks, if any
        (%inode-put fs jino in)
        (let ((sb (fs-sb fs)))
          (when (= (aref sb #xFD) 1)       ; EXT3_JNL_BACKUP_BLOCKS: the superblock's copy of the map
            (replace sb in :start1 #x10C :start2 #x28 :end2 (+ #x28 60))
            (%put32 sb (+ #x10C 60) (%u32 in #x6C)) (%put32 sb (+ #x10C 64) (%u32 in 4))))
        (%mark-blocks fs (mapcar (lambda (r) (cons (second r) (third r))) runs) nil)))))

;;; ---- 2. blocks --------------------------------------------------------------------------------

(defun %copy-blocks (fs from to n)
  (let ((bs (fs-block-size fs)))
    (loop for k from 0 below n by 256
          do (let ((m (min 256 (- n k))))
               (%write-data-blocks fs (+ to k) (%dev-read fs (* (+ from k) bs) (* m bs)))))))

(defun %move-file-blocks (fs ino cut)
  "Inode INO's data and tree blocks past CUT, to blocks inside it."
  (let* ((in (%inode fs ino)) (runs (%mapping fs in)) (new nil) (freed nil)
         (goal (min (floor (1- ino) (fs-inodes-per-group fs)) (1- (%usable-groups fs)))))
    (dolist (r runs)
      (destructuring-bind (lb pb len u) r
        (let ((keep (max 0 (min len (- cut pb)))))          ; the part before the cut
          (when (plusp keep) (push (list lb pb keep u) new))
          (when (< keep len)
            (let ((plb (+ lb keep)) (ppb (+ pb keep)) (plen (- len keep)))
              (push (cons ppb plen) freed)
              (dolist (f (%alloc-blocks fs plen goal))
                (unless u (%copy-blocks fs ppb (car f) (cdr f)))
                (push (list plb (car f) (cdr f) u) new)
                (incf plb (cdr f)) (incf ppb (cdr f))))))))
    (%set-extents fs ino in (%merge-runs new))         ; rebuilt inside: *ALLOC-GROUPS*
    (%inode-put fs ino in)
    (when freed (%mark-blocks fs freed nil))))

(defun %xattr-block-csum (fs b blk)
  (when (%metadata-csum-p fs)
    (let ((le (%octets 8)))
      (%put32 le 0 (ldb (byte 32 0) b)) (%put32 le 4 (ash b -32))
      (%put32 blk #x10 0)
      (%put32 blk #x10 (ext4-crc32c blk (ext4-crc32c le (fs-csum-seed fs))))))
  blk)

(defun %move-xattr-block (fs old inos)
  (let* ((new (car (first (%alloc-blocks fs 1 0))))
         (blk (%xattr-block-csum fs new (%read-block fs old))))
    (%write-block fs new blk)
    (dolist (ino inos)
      (let ((in (%inode fs ino)))
        (when (= (%xattr-block in) old)
          (%put32 in #x68 (ldb (byte 32 0) new)) (%put16 in #x76 (ash new -32))
          (%inode-put fs ino in))))
    (%mark-blocks fs (list (cons old 1)) nil)))

;;; ---- 3. inode numbers --------------------------------------------------------------------------

(defun %dx-node-blocks (fs dir-in runs)
  "An htree directory's index nodes, as logical blocks (the root, 0, among them)."
  (let ((nodes (list 0)) (root (%read-block fs (%logical->physical runs 0))))
    (labels ((walk (node at level)
               (let ((count (%u16 node (+ at 2))))
                 (dotimes (i count)
                   (let ((child (%u32 node (+ at (* 8 i) 4))))
                     (when (plusp level)
                       (push child nodes)
                       (walk (%read-block fs (%logical->physical runs child)) 8 (1- level))))))))
      (when (logtest (%inode-flags dir-in) +flag-index+)
        (walk root (+ #x18 (aref root #x1D)) (aref root #x1E))))
    nodes))

(defun %rewrite-dir (fs dir-ino map)
  "Directory DIR-INO's blocks with every entry naming an inode in MAP (old -> new)
   renumbered, and its checksums (seeded with DIR-INO, its number now) made again."
  (let* ((bs (fs-block-size fs)) (in (%inode fs dir-ino)) (runs (%inode-runs fs in))
         (index (logtest (%inode-flags in) +flag-index+))
         (nodes (and index (%dx-node-blocks fs in runs))))
    (dolist (r runs)
      (destructuring-bind (lb pb len u) r
        (unless u
          (dotimes (k len)
            (when (< (* (+ lb k) bs) (%inode-size fs in))
              (let* ((p (+ pb k)) (blk (%read-block fs p)) (o 0)
                     (node (member (+ lb k) nodes))
                     (end (if (and (not node) (%dir-tail-p fs blk)) (- bs 12) bs)))
                ;; the entries (an index node's are \".\" and \"..\" in the root, or one empty
                ;; entry spanning the block)
                (loop while (< o end)
                      do (let ((ino (%u32 blk o)) (rec (%u16 blk (+ o 4))))
                           (when (< rec 8) (return))
                           (let ((to (and (plusp ino) (gethash ino map))))
                             (when to (%put32 blk o to)))
                           (when (and node (= (+ lb k) 0) (>= o 12)) (return))  ; the root: only . and ..
                           (incf o rec)))
                (if node
                    (%dx-put-node fs dir-ino in p blk (if (= (+ lb k) 0) (+ #x18 (aref blk #x1D)) 8))
                    (%dir-block-put fs dir-ino in p blk))))))))))

(defun %reseal-extent-tree (fs ino in)
  "IN's extent blocks' checksums, seeded with INO (its number now)."
  (when (%metadata-csum-p fs)
    (multiple-value-bind (all tree) (%extent-tree-blocks fs in)
      (declare (ignore all))
      (dolist (r tree)
        (let* ((b (car r)) (node (%read-block fs b)) (tail (+ 12 (* 12 (%u16 node 4)))))
          (%put32 node tail (ext4-crc32c node (%inode-seed fs ino in) 0 tail))
          (%write-block fs b node))))))

(defun %renumber-batch (fs olds refs map)
  "Give each inode of OLDS a number inside the cut: the inode copied, its extent blocks
   resealed, every directory naming it rewritten, the old number freed.  REFS: old
   inode -> directories (their first numbers) that name it; MAP: every old -> new so far."
  (let ((batch (make-hash-table)) (dirs nil))
    (dolist (old olds)
      (let* ((in (%inode fs old)) (dirp (eq (%inode-type in) :directory))
             (new (%alloc-inode fs (floor (1- old) (fs-inodes-per-group fs)) dirp)))
        (setf (gethash old batch) new (gethash old map) new)
        (%inode-put fs new in)
        (when (logtest (%inode-flags in) +flag-extents+) (%reseal-extent-tree fs new in))
        ;; the old copy retired as a deleted inode (no links, a dtime): fsck counts an inode
        ;; with links as live whatever its bitmap says, and its blocks are the new one's now
        (let ((dead (copy-seq in)))
          (%put16 dead #x1A 0)
          (%set-times dead '(:dtime) (%now))
          (%inode-put fs old dead))
        (%free-inode-number fs old dirp)
        (dolist (d (gethash old refs)) (pushnew d dirs))))
    ;; directories by their numbers now (MAP has every one moved so far, this batch's too)
    (dolist (d dirs)
      (%rewrite-dir fs (gethash d map d) batch))
    batch))

;;; ---- the whole -----------------------------------------------------------------------------------

(defun %shrink-moving (fs new-block-count)
  (multiple-value-bind (plan scan) (%move-plan fs new-block-count)
    (when (eq (first plan) :refused) (error "ext4: cannot shrink: ~a" (second plan)))
    (let* ((ipg (fs-inodes-per-group fs))
           (new-groups (floor (- new-block-count (fs-first-data-block fs)) (fs-blocks-per-group fs)))
           (cut-ino (* new-groups ipg))
           (*alloc-groups* new-groups))
      ;; 1. the journal (in place: it is what would carry the rest)
      (when (getf plan :journal-moves)
        (%progress :journal 0 1)
        (%move-journal fs)
        (setf (ss-movers scan) (remove (%u32 (fs-sb fs) 224) (ss-movers scan))))
      ;; 2. blocks, a batch to a transaction
      (let ((files (ss-movers scan)) (done 0) (total (length (ss-movers scan))))
        (loop while files
              do (%with-tx (fs)
                   (loop while (and files (< (hash-table-count (fs-tx fs)) *shrink-batch-blocks*))
                         do (%move-file-blocks fs (pop files) new-block-count) (incf done)))
                 (%progress :blocks done total)))
      (let ((xs nil)) (maphash (lambda (b inos) (push (cons b inos) xs)) (ss-xattr scan))
        (loop while xs
              do (%with-tx (fs)
                   (loop while (and xs (< (hash-table-count (fs-tx fs)) *shrink-batch-blocks*))
                         do (let ((x (pop xs))) (%move-xattr-block fs (car x) (cdr x)))))))
      ;; 3. inode numbers: who names whom, then batches
      (when (ss-renumber scan)
        (let ((refs (make-hash-table)) (want (make-hash-table)) (map (make-hash-table)))
          (dolist (i (ss-renumber scan)) (setf (gethash i want) t))
          (dolist (d (ss-dirs scan))
            (dolist (e (%directory-entries fs d))
              (when (gethash (third e) want) (pushnew d (gethash (third e) refs)))))
          (let ((olds (ss-renumber scan)) (done 0) (total (length (ss-renumber scan))))
            (loop while olds
                  do (%with-tx (fs)
                       (let ((batch nil))
                         (loop while (and olds (< (length batch) 64))
                               ;; not (push (pop olds) batch): Modus's closure conversion misses
                               ;; an assignment inside PUSH's value form (OLDS never shrinks)
                               do (let ((o (car olds))) (setq olds (cdr olds)) (push o batch)))
                         (incf done (hash-table-count (%renumber-batch fs (nreverse batch) refs map)))))
                     (%progress :inodes done total)))
          ;; the superblock names some inodes (the journal's backup, last orphan): none moved
          (when (gethash (%u32 (fs-sb fs) 224) map) (error "ext4: the journal inode was renumbered"))))
      ;; 4. the groups past the end
      (setq *alloc-groups* nil)
      (clrhash (fs-gd-cache fs))
      (let* ((meta (%dropped-metadata fs new-groups))
             (left (loop for g from new-groups below (fs-groups fs)
                         for why = (%dropped-group-still-used fs g meta)
                         when why collect why)))
        (when left (error "ext4: after moving, ~a" (first left))))
      (%progress :drop 0 1)
      (%drop-groups fs new-block-count)
      new-block-count)))

(defun %dropped-metadata (fs new-groups)
  "Block -> T for the metadata of the groups from NEW-GROUPS on (wherever flex_bg put it)."
  (let ((meta (make-hash-table)))
    (loop for h from new-groups below (fs-groups fs)
          do (dolist (r (%group-metadata fs h))
               (loop for b from (car r) below (+ (car r) (cdr r)) do (setf (gethash b meta) t))))
    meta))

(defun %dropped-group-still-used (fs g meta)
  "NIL when group G (to be dropped) holds nothing but metadata (META, %dropped-metadata's,
   and its own superblock copy); else why not."
  (let* ((gd (%gd fs g)) (ipg (fs-inodes-per-group fs)))
    (cond ((< (%gd-free-inodes fs gd) ipg) (format nil "group ~d still has inodes in use" g))
          ((and (%uninit-bg-p fs) (logtest (%u16 gd #x12) +bg-block-uninit+)) nil)
          (t (let* ((base (%group-first-block fs g)) (n (%group-block-count fs g))
                    (bm (%read-block fs (%gd-block-bitmap fs g)))
                    (super (if (%group-has-super-p fs g)
                               (+ 1 (%gdt-blocks fs (fs-groups fs))
                                  (if (logtest (fs-compat fs) +compat-resize-inode+) (%u16 (fs-sb fs) #xCE) 0))
                               0)))
               ;; bytes with no bit set are skipped whole: a dropped group is mostly empty
               (dotimes (k (ceiling n 8) nil)
                 (unless (zerop (aref bm k))
                   (loop for i from (* 8 k) below (min n (* 8 (1+ k)))
                         when (and (%bit bm i) (>= i super) (not (gethash (+ base i) meta)))
                           do (return-from %dropped-group-still-used
                                (format nil "block ~d in group ~d is still in use" (+ base i) g))))))))))
