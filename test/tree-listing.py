#!/usr/bin/env python3
"""tree-listing.py DIR -- the listing test/walk.lisp prints for an image made from DIR."""
import os, sys
def crc32c(b):
    c = 0xFFFFFFFF
    for x in b:
        c ^= x
        for _ in range(8): c = (c >> 1) ^ (0x82F63B78 if c & 1 else 0)
    return c ^ 0xFFFFFFFF
root = sys.argv[1]; out = []
for d, dirs, files in os.walk(root):
    for n in dirs + files:
        p = os.path.join(d, n); rel = '/' + os.path.relpath(p, root)
        if os.path.islink(p):
            t = os.readlink(p).encode(); out.append('l %s %d %d' % (rel, len(t), crc32c(t)))
        elif os.path.isdir(p): out.append('d %s 0 0' % rel)
        else:
            b = open(p, 'rb').read(); out.append('f %s %d %d' % (rel, len(b), crc32c(b)))
for l in sorted(out): print(l)
