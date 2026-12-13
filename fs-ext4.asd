;;;; fs-ext4.asd -- ext2/3/4 in pure Common Lisp: read, write with the journal, format,
;;;; shrink, mount.
;;;;
;;;;   (asdf:load-system "fs-ext4")
;;;;
;;;; lib/ext4.lisp defines the package and must load first, hence :serial.
;;;; (asdf:test-system "fs-ext4"), which bin/test runs, is test/offline-test.lisp: no host
;;;; tools.  The test/run-*.sh oracles need e2fsprogs and are run by hand.

(defsystem "fs-ext4"
  :description "Pure Common Lisp ext2/ext3/ext4: read, journalled writes, format, shrink, a mount adapter."
  :author "ynniv"
  :license "MIT"
  :version "0.2.0"
  :serial t
  :components ((:file "lib/ext4") (:file "lib/ext4-write") (:file "lib/ext4-resize") (:file "lib/ext4-shrink-move")
               (:file "lib/ext4-format") (:file "lib/ext4-mount"))
  :in-order-to ((test-op (test-op "fs-ext4/test"))))

(defsystem "fs-ext4/test"
  :description "fs-ext4's offline tests: filesystems it formats in memory, worked, crashed, checked."
  :depends-on ("fs-ext4")
  :components ((:file "test/offline-test"))
  ;; RUN signals an error on a failure: test-op ignores what PERFORM returns.
  :perform (test-op (o c) (uiop:symbol-call :fs-ext4.offline-test :run)))
