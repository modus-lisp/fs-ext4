#!/usr/bin/env python3
"""make-tree.py DIR -- the tree the oracle images are made from: edge cases for a reader."""
import os, sys, random
r = random.Random(42); root = sys.argv[1]; os.makedirs(root)
def w(p, data):
    p = os.path.join(root, p); os.makedirs(os.path.dirname(p), exist_ok=True); open(p, 'wb').write(data)
for n in [0, 1, 59, 60, 61, 1023, 1024, 1025, 4095, 4096, 4097, 100000, 300001]:
    w('sizes/f%d' % n, bytes(r.getrandbits(8) for _ in range(n)))
w('a/b/c/d/e/f/g/deep.txt', b'deep\n')
w('unicode/café-日本.txt', 'héllo\n'.encode())
for i in range(300):   # past one block of entries: an htree directory
    w('many/entry-with-a-longish-name-%04d' % i, b'%d\n' % i)
os.symlink('sizes/f100000', os.path.join(root, 'fast-link'))
os.symlink('a/b/c/d/e/f/g/' + 'x' * 80 + '/../deep.txt', os.path.join(root, 'slow-link'))
os.symlink('/a/b/c', os.path.join(root, 'abs-link'))
# sparse: 24 data runs with holes between them -> more extents than the inode holds
p = os.path.join(root, 'sparse.bin')
with open(p, 'wb') as f:
    for i in range(24):
        f.seek(i * 65536); f.write(bytes([i + 1]) * 4096)
os.makedirs(os.path.join(root, 'empty-dir'))
