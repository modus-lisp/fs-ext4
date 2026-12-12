#!/bin/bash
# test/run-write.sh -- the writer against e2fsprogs.  For each layout: an image made with
# mke2fs -d from test/make-tree.py's tree, files created and rewritten by test/write.lisp,
# then e2fsck -fn must find nothing wrong and debugfs must read back every byte written.
# Then journal replay: the images test/run-journal.sh leaves needing recovery, replayed by
# test/write.lisp, must equal e2fsck -E journal_only's replay byte for byte (the superblock
# aside: its write time) and check clean.
# Needs run-oracle.sh's and run-journal.sh's images.  LISP=sbcl or a modus CLI.
set -u
cd "$(dirname "$0")/.."; O=${TMPDIR:-/tmp}/fs-ext4-oracle; J=${TMPDIR:-/tmp}/fs-ext4-journal
T=${TMPDIR:-/tmp}/fs-ext4-write; rm -rf "$T"; mkdir -p "$T"; LISP=${LISP:-sbcl}; fail=0
files() { # NAME BASE-IMAGE
  local n=$1; cp "$O/$2.img" "$T/$n.img"; mkdir -p "$T/$n.out"
  "$LISP" --script test/write.lisp files "$T/$n.img" "$T/$n.out" > "$T/$n.log" 2>&1
  grep -q '^WROTE' "$T/$n.log" || { echo "FAIL $n: $(tail -3 "$T/$n.log")"; fail=1; return; }
  /sbin/e2fsck -fn "$T/$n.img" > "$T/$n.fsck" 2>&1 || { echo "FAIL $n: e2fsck"; grep -v '^Pass\|^e2fsck\|^ *$' "$T/$n.fsck" | head -8; fail=1; return; }
  local bad=0
  while read -r k p; do
    /sbin/debugfs -R "dump \"$p\" $T/$n.out/$k.got" "$T/$n.img" >/dev/null 2>&1
    cmp -s "$T/$n.out/$k" "$T/$n.out/$k.got" || { echo "  $n: $p differs"; bad=1; }
  done < "$T/$n.out/manifest"
  local skipped; skipped=$(grep -o 'SKIPPED [0-9]*' "$T/$n.log" | grep -o '[0-9]*$')
  if [[ $n != *inline* && $skipped != 0 ]]; then echo "  $n: $skipped writes refused"; bad=1; fi
  [[ $bad == 0 ]] && echo "ok   $n ($(wc -l < "$T/$n.out/manifest") files, $skipped refused: inline-data directories)" || fail=1
}
replay() { # NAME
  local n=$1; cp "$J/$n.img" "$T/r-$n.img"
  "$LISP" --script test/write.lisp replay "$T/r-$n.img" > "$T/r-$n.log" 2>&1
  grep -q '^REPLAYED' "$T/r-$n.log" || { echo "FAIL replay $n: $(tail -3 "$T/r-$n.log")"; fail=1; return; }
  local d; d=$(cmp -l "$T/r-$n.img" "$J/$n.fixed.img" | awk '$1<1025||$1>2048' | wc -l)
  # e2fsck must judge both replays alike (inode-table's is broken on purpose)
  /sbin/e2fsck -fn "$T/r-$n.img" > "$T/r-$n.fsck" 2>&1; local a=$?
  /sbin/e2fsck -fn "$J/$n.fixed.img" > "$T/r-$n.fsck-want" 2>&1; local b=$?
  if [[ $d == 0 && $a == $b ]]; then echo "ok   replay $n ($(cat "$T/r-$n.log"))"
  else echo "FAIL replay $n: $d bytes differ outside the superblock"; cmp -l "$T/r-$n.img" "$J/$n.fixed.img" | head -5
       grep -v '^Pass\|^e2fsck\|^ *$' "$T/r-$n.fsck" | head -5; fail=1; fi
}
# htree directories: e2fsck -D indexes the ones mke2fs -d left linear
for l in ext4-default ext4-1k; do cp "$O/$l.img" "$O/$l-htree.img"; /sbin/e2fsck -fyD "$O/$l-htree.img" >/dev/null 2>&1
  /sbin/debugfs -R "stat /many" "$O/$l-htree.img" 2>/dev/null | grep -q 'Flags: 0x81000' || { echo "FAIL $l-htree: /many is not an htree"; fail=1; }; done
for l in ext4-default-htree ext4-1k-htree ext4-default ext4-1k ext4-2k ext4-32bit ext4-meta-bg ext4-nojournal ext4-inline; do files "$l" "$l"; done
for c in two-copies two-copies-csum 1k-blocks 32bit ext3 revoke inode-table; do replay "$c"; done
exit $fail
