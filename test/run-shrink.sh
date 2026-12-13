#!/bin/bash
# test/run-shrink.sh -- ext4-shrink against e2fsprogs: images (sparse files) made with mke2fs -d
# from test/make-tree.py's tree, shrunk by whole groups; e2fsck -fn must find nothing wrong,
# dumpe2fs must report the new size, test/walk.lisp must still list the tree exactly, and
# files written afterwards must check too.  Cuts that would need data moved are refused.
# Needs run-oracle.sh's tree listing.  LISP=sbcl or a modus CLI.
set -u
cd "$(dirname "$0")/.."; O=${TMPDIR:-/tmp}/fs-ext4-oracle; T=${TMPDIR:-/tmp}/fs-ext4-shrink
rm -rf "$T"; mkdir -p "$T"; LISP=${LISP:-sbcl}; fail=0
python3 test/make-tree.py "$T/tree"
mk() { /sbin/mke2fs -q -F -d "$T/tree" "${@:3}" "$T/$1.img" "$2" > "$T/$1.mk" 2>&1 || { echo "FAIL $1: mke2fs"; fail=1; return 1; }; }
shrink() { "$LISP" --script test/write.lisp shrink "$T/$1.img" "$2" > "$T/$1.log" 2>&1; }
ok_case() { # NAME SIZE GROUPS MKE2FS-ARGS... -- shrink must succeed and check clean
  local n=$1 size=$2 g=$3; shift 3; mk "$n" "$size" "$@" || return
  shrink "$n" "$g"; grep -q '^SHRUNK' "$T/$n.log" || { echo "FAIL $n: $(grep -m1 'PLAN\|rror' "$T/$n.log")"; fail=1; return; }
  local why=""
  /sbin/e2fsck -fn "$T/$n.img" > "$T/$n.fsck" 2>&1 || why="e2fsck: $(grep -v '^Pass\|^e2fsck\|^ *$' "$T/$n.fsck" | head -4 | tr '\n' '|')"
  local want; want=$(grep -o 'SHRUNK [0-9]*' "$T/$n.log" | grep -o '[0-9]*')
  [[ $(/sbin/dumpe2fs -h "$T/$n.img" 2>/dev/null | awk -F: '/^Block count/{gsub(/ /,"",$2);print $2}') == "$want" ]] || why="$why dumpe2fs size"
  "$LISP" --script test/walk.lisp "$T/$n.img" 2>/dev/null | grep -v JOURNAL | diff -q - "$O/want" >/dev/null || why="$why walk differs"
  mkdir -p "$T/$n.out"; "$LISP" --script test/write.lisp files "$T/$n.img" "$T/$n.out" > "$T/$n.wlog" 2>&1
  grep -q '^WROTE' "$T/$n.wlog" && /sbin/e2fsck -fn "$T/$n.img" > "$T/$n.fsck2" 2>&1 || why="$why writes after: $(tail -1 "$T/$n.wlog") $(grep -v '^Pass\|^e2fsck\|^ *$' "$T/$n.fsck2" 2>/dev/null | head -2 | tr '\n' '|')"
  [[ -z $why ]] && echo "ok   $n ($(grep -o 'PLAN.*' "$T/$n.log" | cut -c1-90))" || { echo "FAIL $n:$why"; fail=1; }
}
move_case() { # NAME SIZE GROUPS MKE2FS-ARGS... -- a moving shrink; e2fsck must have nothing to say
  local n=$1 size=$2 g=$3; shift 3; mk "$n" "$size" "$@" || return
  "$LISP" --script test/shrink-move.lisp "$T/$n.img" "$g" > "$T/$n.log" 2>&1
  grep -q '^SHRUNK' "$T/$n.log" || { echo "FAIL $n: $(grep -m1 'REFUSED\|rror' "$T/$n.log")"; fail=1; return; }
  local why=""
  /sbin/e2fsck -fn "$T/$n.img" > "$T/$n.fsck" 2>&1 && ! grep -q 'Fix?' "$T/$n.fsck" || why="e2fsck: $(grep -v '^Pass\|^e2fsck\|^ *$' "$T/$n.fsck" | head -4 | tr '\n' '|')"
  "$LISP" --script test/walk.lisp "$T/$n.img" 2>/dev/null | grep -v JOURNAL | diff -q - "$O/want" >/dev/null || why="$why walk differs"
  [[ -z $why ]] && echo "ok   $n ($(grep -o 'PLAN.*' "$T/$n.log" | cut -c1-90))" || { echo "FAIL $n:$why"; fail=1; }
}
refused() { # NAME SIZE GROUPS MKE2FS-ARGS...
  local n=$1 size=$2 g=$3; shift 3; mk "$n" "$size" "$@" || return
  cp "$T/$n.img" "$T/$n.before"; shrink "$n" "$g"
  if grep -q ':REFUSED' "$T/$n.log" && cmp -s "$T/$n.img" "$T/$n.before"; then echo "ok   $n refused: $(grep -o '"[^"]*"' "$T/$n.log" | head -1)"
  else echo "FAIL $n: not refused: $(head -2 "$T/$n.log")"; fail=1; fi; rm -f "$T/$n.before"
}
ok_case flex-4k      2560M max -t ext4                      # dropped groups' metadata in group 0
ok_case noflex-4k    2560M max -t ext4 -O ^flex_bg          # each group's metadata its own
ok_case gdtcsum-32   2560M max -t ext4 -O ^64bit,^metadata_csum
ok_case nojournal    2560M 12 -t ext4 -O ^has_journal
ok_case flex-1k      300M max -t ext4 -b 1024
# the descriptor table shrinks, so the resize inode goes and its reserved blocks are freed,
# in backup groups that are still BLOCK_UNINIT; the new last group is BLOCK_UNINIT too
move_case gdt-uninit 264M 32 -t ext4 -b 1024 -O ^64bit,^has_journal
refused data-in-cut  2560M 10 -t ext4                       # the journal lies in group 10
refused backup-group 2560M 9 -t ext4 -O ^has_journal        # would drop group 9's superblock copy
refused gdt-shrinks  1100M 2 -t ext4 -b 1024 -O ^resize_inode  # 1 KB blocks: 32 descriptors a block
refused not-boundary 2560M =2700000 -t ext4
exit $fail
