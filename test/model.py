#!/usr/bin/env python3
"""model.py LOG DIR [UPTO] -- apply test/ops.lisp's log to an empty directory DIR (the
operations of BEGIN 0 .. BEGIN UPTO-1 when UPTO is given), as Linux does them."""
import os, sys
log, root = sys.argv[1], sys.argv[2]
upto = int(sys.argv[3]) if len(sys.argv) > 3 else None
def data(n, seed):
    x, out = seed, bytearray(n)
    for i in range(n):
        x = (x * 1103515245 + 12345) % 2147483648; out[i] = (x >> 16) & 0xFF
    return bytes(out)
P = lambda p: root + p
for line in open(log, encoding='utf-8'):
    w = line.rstrip('\n').split(' ')
    if w[0] == 'BEGIN':
        if upto is not None and int(w[1]) >= upto: break
        continue
    if w[0] == '#': continue
    op = w[0]
    if op == 'mkdir': os.mkdir(P(w[1]))
    elif op == 'write':
        with open(P(w[1]), 'wb') as f: f.write(data(int(w[2]), int(w[3])))
    elif op == 'wrange':
        p, pos, n, s = P(w[1]), int(w[2]), int(w[3]), int(w[4])
        with open(p, 'r+b') as f: f.seek(pos); f.write(data(n, s))
    elif op == 'trunc': os.truncate(P(w[1]), int(w[2]))
    elif op == 'delete':
        p = P(w[1])
        if os.path.isdir(p) and not os.path.islink(p): os.rmdir(p)
        else: os.unlink(p)
    elif op == 'rename': os.rename(P(w[1]), P(w[2]))
    elif op == 'symlink': os.symlink(w[2], P(w[1]))
    elif op == 'link': os.link(P(w[1]), P(w[2]), follow_symlinks=False)
    else: sys.exit('model.py: unknown operation ' + line)
