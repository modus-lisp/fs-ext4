;;;; fs-ext4.asd -- ext2/3/4 reader and writer in pure Common Lisp.
;;;;
;;;;   (asdf:load-system "fs-ext4")
;;;;
;;;; test/run-oracle.sh checks it against e2fsprogs (mke2fs -d, debugfs, e2fsck): host
;;;; tools, run by hand.  (asdf:test-system "fs-ext4") is the offline part.

(defsystem "fs-ext4"
  :description "Pure Common Lisp ext2/ext3/ext4 reader and writer, journal replay included."
  :version "0.1.0"
  :serial t
  :components ((:file "lib/ext4") (:file "lib/ext4-write") (:file "lib/ext4-resize")))
