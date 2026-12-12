#!/bin/bash
# test/run-journal.sh -- journal recovery against e2fsck: debugfs writes transactions into an
# image's journal and leaves it needing recovery; test/walk.lisp reads it through its replay
# overlay, and must list exactly what the image lists once e2fsck has replayed it (and done
# nothing else: -E journal_only).
# Needs test/run-oracle.sh's images ($TMPDIR/fs-ext4-oracle).  LISP=sbcl or a modus CLI.
set -u
cd "$(dirname "$0")/.."; O=${TMPDIR:-/tmp}/fs-ext4-oracle; T=${TMPDIR:-/tmp}/fs-ext4-journal
rm -rf "$T"; mkdir -p "$T"; LISP=${LISP:-sbcl}; fail=0
python3 -c "
import sys; d=sys.argv[1]
open(d+'/j1','wb').write(b'J'*4096); open(d+'/j2','wb').write(b'K'*4096); open(d+'/j3','wb').write(b'L'*1024)" "$T"
walk() { "$LISP" --script test/walk.lisp "$1"; }
blk() { /sbin/debugfs -R "bmap $2 0" "$1" 2>/dev/null; }
case_() { # NAME BASE-IMAGE DEBUGFS-COMMANDS (\n-separated; @F4096@ = /sizes/f4096's block)
  local n=$1 base=$2 cmds=$3
  cp "$O/$base.img" "$T/$n.img"
  local b; b=$(blk "$T/$n.img" /sizes/f4096); local b2; b2=$(blk "$T/$n.img" /sizes/f1024)
  local it; it=$(/sbin/debugfs -R "imap /sizes/f1024" "$T/$n.img" 2>/dev/null | grep -o 'located at block [0-9]*' | grep -o '[0-9]*$')
  printf '%b\n' "$cmds" | sed "s/@F4096@/$b/g; s/@F1024@/$b2/g; s/@ITABLE@/$it/g; s|@T@|$T|g" > "$T/$n.cmds"
  /sbin/debugfs -w -f "$T/$n.cmds" "$T/$n.img" > "$T/$n.dbg" 2>&1
  /sbin/dumpe2fs -h "$T/$n.img" 2>/dev/null | grep -q needs_recovery || { echo "FAIL $n: debugfs left no journal to recover"; fail=1; return; }
  cp "$T/$n.img" "$T/$n.fixed.img"; /sbin/e2fsck -E journal_only -y "$T/$n.fixed.img" > "$T/$n.fsck" 2>&1
  walk "$T/$n.img" > "$T/$n.got" 2>"$T/$n.err"; walk "$T/$n.fixed.img" > "$T/$n.want" 2>>"$T/$n.err"
  if grep -q 'JOURNAL NEEDS-RECOVERY' "$T/$n.got" && diff -q <(grep -v JOURNAL "$T/$n.got") <(grep -v JOURNAL "$T/$n.want") >/dev/null \
     && ! diff -q <(grep -v JOURNAL "$T/$n.got") "$O/want" >/dev/null; then echo "ok   $n"
  else echo "FAIL $n"; diff <(grep -v JOURNAL "$T/$n.got") <(grep -v JOURNAL "$T/$n.want") | head -5; tail -3 "$T/$n.err"; fail=1; fi
}
# the later of two copies wins
case_ two-copies      ext4-default 'jo\njw -b @F4096@ @T@/j1\njw -b @F4096@ @T@/j2\njc'
case_ two-copies-csum ext4-default 'jo -c\njw -b @F4096@ @T@/j1\njw -b @F4096@ @T@/j2\njc'
case_ 1k-blocks       ext4-1k      'jo -c\njw -b @F1024@ @T@/j3\njc'
case_ 32bit           ext4-32bit   'jo\njw -b @F4096@ @T@/j1\njc'
case_ ext3            ext3         'jo\njw -b @F4096@ @T@/j1\njc'
# a revoke in a later transaction cancels the earlier copy; another block still replays
case_ revoke          ext4-default 'jo -c\njw -b @F4096@ @T@/j1\njw -r @F4096@\njw -b @F1024@ @T@/j2\njc'
# metadata through the journal: the inode table block holding /sizes/f1024, zeroed --
# every inode in it becomes empty (the walk then lists those files as gone or empty)
case_ inode-table     ext4-default 'jo -c\njw -b @ITABLE@ /dev/zero\njc'
exit $fail
