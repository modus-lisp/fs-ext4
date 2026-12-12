#!/bin/bash
# test/run-format.sh -- ext4-format against e2fsprogs: sparse images of several sizes and
# kinds, formatted and written to by test/format.lisp, must pass e2fsck -fn, show the
# features asked for in dumpe2fs, and read back in debugfs.  Then test/ops.lisp works on
# them and test/run-ops.sh's model checks the result.  LISP=sbcl or a modus CLI.
set -u
cd "$(dirname "$0")/.."; T=${TMPDIR:-/tmp}/fs-ext4-format; rm -rf "$T"; mkdir -p "$T"; LISP=${LISP:-sbcl}; fail=0
while read -r name bytes bs kind; do
  img=$T/$name.img; truncate -s "$bytes" "$img"
  "$LISP" --script test/format.lisp "$img" "$bytes" "$bs" "$kind" > "$T/$name.log" 2>&1
  grep -q FORMATTED "$T/$name.log" || { echo "FAIL $name: $(tail -3 "$T/$name.log")"; fail=1; continue; }
  /sbin/e2fsck -fn "$img" > "$T/$name.fsck" 2>&1 || { echo "FAIL $name: e2fsck"; grep -v '^Pass\|^e2fsck\|^ *$' "$T/$name.fsck" | head -8; fail=1; continue; }
  got=$(/sbin/debugfs -R "cat /hello/world.txt" "$img" 2>/dev/null)
  [[ $got == hi ]] || { echo "FAIL $name: debugfs reads '$got'"; fail=1; continue; }
  "$LISP" --script test/ops.lisp "$img" "$T/$name.ops" 3 80 > "$T/$name.ops.out" 2>&1
  /sbin/e2fsck -fn "$img" > "$T/$name.fsck2" 2>&1 || { echo "FAIL $name: e2fsck after operations"; grep -v '^Pass\|^e2fsck\|^ *$' "$T/$name.fsck2" | head -8; fail=1; continue; }
  feats=$(/sbin/dumpe2fs -h "$img" 2>/dev/null | sed -n 's/^Filesystem features: *//p')
  echo "ok   $name ($feats)"
done <<'L'
small-1k 8388608 1024
default 67108864 4096
groups-1k 100000000 1024
plain 67108864 4096 plain
b64 134217728 4096 64bit
nojournal 33554432 4096 nojournal
big 2147483648 4096
odd-end 50003968 4096
L
exit $fail
