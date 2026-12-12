#!/bin/bash
# test/run-ops.sh -- random operations and crashes against e2fsprogs.
#  ops:   test/ops.lisp's random operations on each layout; e2fsck -fn must find nothing
#         wrong, and debugfs's copy of /t must equal test/model.py's (Linux's) result.
#  crash: one run of operations stopped at every Nth write or flush (writes since the last
#         flush partly lost).  e2fsck replays the journal; then it must check clean and /t
#         must be the state before or after the operation that was cut short (a write
#         over existing data, as ordered mode allows, may be partly there).
#         EXT4-REPLAY-JOURNAL on a second copy must leave the same bytes as e2fsck's.
# Needs run-oracle.sh's images.  LISP=sbcl or a modus CLI.  STRIDE (default 7) for crash.
set -u
cd "$(dirname "$0")/.."; O=${TMPDIR:-/tmp}/fs-ext4-oracle; T=${TMPDIR:-/tmp}/fs-ext4-ops
rm -rf "$T"; mkdir -p "$T"; LISP=${LISP:-sbcl}; STRIDE=${STRIDE:-7}; fail=0
listing() { # IMAGE OUT: debugfs's /t as tree-listing.py sees it
  rm -rf "$2.d"; mkdir -p "$2.d"; /sbin/debugfs -R "rdump /t $2.d" "$1" >/dev/null 2>&1
  python3 test/tree-listing.py "$2.d/t" > "$2"
}
model() { # LOG OUT [UPTO]
  rm -rf "$2.d"; mkdir -p "$2.d"; python3 test/model.py "$1" "$2.d" ${3:-} && python3 test/tree-listing.py "$2.d/t" > "$2"
}
# a layout with a v3-checksummed journal
cp "$O/ext4-default.img" "$O/ext4-jcsum.img"; printf 'jo -c\njc\n' | /sbin/debugfs -w -f - "$O/ext4-jcsum.img" >/dev/null 2>&1
for l in ${LAYOUTS:-ext4-default ext4-jcsum ext4-1k ext4-2k ext4-32bit ext4-meta-bg ext4-nojournal ext4-default-htree}; do
  [[ -f $O/$l.img ]] || { echo "skip $l (no image: run run-write.sh first for -htree)"; continue; }
  for seed in ${SEEDS:-1 2}; do
    n=$l-$seed; cp "$O/$l.img" "$T/$n.img"
    "$LISP" --script test/ops.lisp "$T/$n.img" "$T/$n.log" "$seed" "${NOPS:-150}" > "$T/$n.out" 2>&1
    grep -q '^EVENTS' "$T/$n.out" || { echo "FAIL $n: $(tail -3 "$T/$n.out")"; fail=1; continue; }
    /sbin/e2fsck -fn "$T/$n.img" > "$T/$n.fsck" 2>&1 || { echo "FAIL $n: e2fsck"; grep -v '^Pass\|^e2fsck\|^ *$' "$T/$n.fsck" | head -8; fail=1; continue; }
    listing "$T/$n.img" "$T/$n.got"; model "$T/$n.log" "$T/$n.want"
    if cmp -s "$T/$n.got" "$T/$n.want"; then
      echo "ok   $n ($(grep -vc '^BEGIN\|^#' "$T/$n.log") done, $(grep -c '^#' "$T/$n.log") refused, $(wc -l < "$T/$n.want") names)"
    else echo "FAIL $n: /t differs"; diff "$T/$n.want" "$T/$n.got" | head -6; fail=1; fi
  done
done
# crashes
for l in ${CRASH_LAYOUTS:-ext4-jcsum ext4-1k}; do
  seed=7; base=$T/c-$l; cp "$O/$l.img" "$base.img"
  "$LISP" --script test/ops.lisp "$base.img" "$base.log" $seed ${CRASH_OPS:-25} > "$base.out" 2>&1
  events=$(grep -o '^EVENTS [0-9]*' "$base.out" | grep -o '[0-9]*$'); [[ -n $events ]] || { echo "FAIL crash $l: $(tail -2 "$base.out")"; fail=1; continue; }
  ok=0; bad=0; torn=0
  for ((k=1; k<=events; k+=STRIDE)); do
    c=$T/c-$l-$k; cp "$O/$l.img" "$c.img"
    "$LISP" --script test/ops.lisp "$c.img" "$c.log" $seed ${CRASH_OPS:-25} $k > "$c.out" 2>&1
    op=$(grep -o '^CRASHED [0-9]*' "$c.out" | grep -o '[0-9]*$'); [[ -n $op ]] || { echo "  $l@$k: no crash: $(tail -1 "$c.out")"; bad=$((bad+1)); continue; }
    cp "$c.img" "$c.ours.img"
    /sbin/e2fsck -E journal_only -y "$c.img" > "$c.replay" 2>&1
    /sbin/e2fsck -fn "$c.img" > "$c.fsck" 2>&1 || { echo "  $l@$k (op $op): e2fsck"; grep -v '^Pass\|^e2fsck\|^ *$' "$c.fsck" | head -4; bad=$((bad+1)); continue; }
    "$LISP" --script test/write.lisp replay "$c.ours.img" > "$c.ours.out" 2>&1
    d=$(cmp -l "$c.img" "$c.ours.img" | awk '$1<1025||$1>2048' | wc -l)
    [[ $d == 0 ]] || { echo "  $l@$k (op $op): our replay differs from e2fsck's in $d bytes"; bad=$((bad+1)); continue; }
    listing "$c.img" "$c.got"; model "$base.log" "$c.before" "$op"; model "$base.log" "$c.after" "$((op+1))"
    if cmp -s "$c.got" "$c.before" || cmp -s "$c.got" "$c.after"; then ok=$((ok+1))
    elif grep -q "^wrange" <(sed -n "/^BEGIN $op\$/,/^BEGIN/p" "$base.log") &&
         [[ $(diff "$c.got" "$c.after" | grep -c '^[<>]') == 2 ]]; then torn=$((torn+1))
    else echo "  $l@$k (op $op): /t is neither before nor after"; diff "$c.after" "$c.got" | head -4; bad=$((bad+1)); fi
  done
  [[ $bad == 0 ]] && echo "ok   crash $l ($ok cut points of $events events, every $STRIDE; $torn torn data writes)" || { echo "FAIL crash $l: $bad of $((ok+bad+torn))"; fail=1; }
done
exit $fail
