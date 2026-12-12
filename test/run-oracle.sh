#!/bin/bash
# test/run-oracle.sh -- fs-ext4 against e2fsprogs: images made with mke2fs -d from one tree, in
# several layouts (32 MB each), each read back whole by test/walk.lisp and compared with the tree.
# LISP=sbcl (default) or a modus CLI.  Needs mke2fs (e2fsprogs 1.43+).
set -u
cd "$(dirname "$0")/.."; T=${TMPDIR:-/tmp}/fs-ext4-oracle; rm -rf "$T"; mkdir -p "$T"
python3 test/make-tree.py "$T/tree"
python3 test/tree-listing.py "$T/tree" > "$T/want"
LISP=${LISP:-sbcl}; fail=0
run() { # NAME MKE2FS-ARGS...
  local n=$1; shift
  /sbin/mke2fs -q -F -d "$T/tree" "$@" "$T/$n.img" 32M > "$T/$n.mk" 2>&1 || { echo "FAIL $n: mke2fs: $(cat "$T/$n.mk")"; fail=1; return; }
  if [[ $LISP == sbcl ]]; then sbcl --script test/walk.lisp "$T/$n.img" > "$T/$n.got" 2>"$T/$n.err"
  else "$LISP" --script test/walk.lisp "$T/$n.img" > "$T/$n.got" 2>"$T/$n.err"; fi
  grep -v '^JOURNAL' "$T/$n.got" | diff -q - "$T/want" >/dev/null \
    && echo "ok   $n ($(grep '^JOURNAL' "$T/$n.got"))" \
    || { echo "FAIL $n"; diff <(grep -v '^JOURNAL' "$T/$n.got") "$T/want" | head -5; tail -3 "$T/$n.err"; fail=1; }
}
run ext4-default  -t ext4 -b 4096
run ext4-1k       -t ext4 -b 1024
run ext4-2k       -t ext4 -b 2048
run ext4-32bit    -t ext4 -O ^64bit,^metadata_csum
run ext4-inline   -t ext4 -O inline_data
run ext4-meta-bg  -t ext4 -O ^resize_inode,meta_bg
run ext4-nojournal -t ext4 -O ^has_journal
run ext3          -t ext3
run ext2-1k       -t ext2 -b 1024
run ext2-4k       -t ext2 -b 4096
exit $fail
