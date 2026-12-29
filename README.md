# fs-ext4

ext2, ext3 and ext4 in pure Common Lisp: read, write with the journal, make, shrink,
and mount. No FFI, no kernel, no root. A filesystem is a byte vector or a device you
supply. The package is `FS-EXT4`.

```lisp
(asdf:load-system "fs-ext4")
(use-package :fs-ext4)

(let ((fs (ext4-open (make-ext4-device :read #'read-fn :write #'write-fn
                                       :flush #'flush-fn :size bytes))))
  (ext4-read-file fs "/etc/hostname")            ; fresh octet vector, or NIL
  (ext4-mkdir fs "/srv/new")
  (ext4-write-file fs "/srv/new/hello.txt" #(104 105 10))
  (ext4-rename fs "/srv/new/hello.txt" "/srv/hi.txt")
  (ext4-delete fs "/srv/new"))
```

A device is four functions: `:read (offset count)` returns octets, `:write (offset
octets)`, `:flush ()` is a write barrier, and `:size` is a number of bytes. An octet
vector given to `ext4-open` is a read-only device.

## API

| Function | Returns |
|---|---|
| `ext4-open source` | a filesystem; a journal needing recovery is replayed in memory, not on the device |
| `ext4-lookup fs path` | the inode number (symlinks followed), or `NIL` |
| `ext4-stat fs path &key follow` | plist `:inode :type :mode :size :links :uid :gid :atime :ctime :mtime :flags` |
| `ext4-directory fs path` | `((NAME TYPE INODE) ...)`, without `.` and `..` |
| `ext4-read-file fs path`, `ext4-read-link fs path` | contents, or a symlink's target |
| `ext4-read-range fs path pos n` | N bytes from POS on: how a file larger than memory is read (the mount does this too) |
| `ext4-write-file fs path octets &key mode uid gid mtime` | creates or replaces a file |
| `ext4-write-range fs path pos octets` | writes into a file (made, grown, holes read as zeros) |
| `ext4-truncate fs path size` | cuts or extends a file |
| `ext4-mkdir fs path &key mode uid gid` | a directory |
| `ext4-delete fs path` | removes a file, symlink, or empty directory |
| `ext4-rename fs from to` | as `rename(2)`: replaces `to`; moves directories between parents |
| `ext4-symlink fs path target`, `ext4-link fs existing new` | links |
| `ext4-sync fs` | a write barrier (each operation already ends with one) |
| `ext4-replay-journal fs` | writes a journal left needing recovery to the device |
| `ext4-format device &key bytes block-size label uuid inode-ratio journal-blocks 64bit metadata-csum` | makes an empty filesystem and opens it |
| `ext4-filesystem fs &key read-only` | a function of `(op path &rest args)`: the mount protocol below |
| `ext4-shrink fs blocks &key move`, `ext4-shrink-plan`, `ext4-largest-shrink` | shrinks by whole block groups; with `:move t`, moving what is in the way |
| `ext4-journal-state`, `ext4-block-size`, `ext4-label`, `ext4-uuid`, `ext4-features` | about the filesystem |

## Crash safety

Every operation is one transaction. Its metadata blocks collect in memory while it runs,
and reads see them. An error throws them away and leaves the disk as it was. On a
filesystem with a journal, the commit follows ext4's ordered mode:

1. File data is written, then flushed.
2. The metadata goes into the journal as a jbd2 transaction, with v2/v3 checksums when
   the journal has them. The commit block is the commit point.
3. The metadata is written to its real place.
4. The journal is marked empty.

A machine stopped at any point recovers with the operation entirely done or not done at
all. The recovery can be Linux's, e2fsck's, or `ext4-replay-journal`'s. Blocks an
operation frees are not reused within it.

There is one exception, which ordered mode also allows: `ext4-write-range` over a
file's existing blocks writes the data in place. A crash there can leave a mix of old
and new bytes, but the metadata stays consistent. Without a journal (`^has_journal`),
blocks are written in place, data first, and that guarantee is lost.

## Mounting on Modus

```lisp
(modus-int::cab-mount "/Volumes/Disk" (fs-ext4:ext4-filesystem fs))
```

`ext4-filesystem` answers Modus's file protocol (the one cl-smb's mount answers):
`:exists :dir-p :size :mtime :read :readdir :create :write-byte :write-bytes :mkdir
:unlink :rename`. Nothing in it names Modus. A writable mount first replays a journal
that needs recovery, as Linux's mount does.

## Scope

- **Read:** ext2, ext3, ext4: extents and block maps, htree and linear directories,
  inline data, fast and slow symlinks, 64bit, meta_bg, flex_bg, uninit_bg, metadata_csum,
  csum_seed. Not read: bigalloc (refused) and encrypted directories.
- **Write:** filesystems with extents (ext4). Files and directories are written as
  extents. Names go into linear directories, or into htree leaves, with full leaves
  split. Every checksum metadata_csum or gdt_csum asks for is kept.
- **Refused before anything is touched:** writes on ext2/ext3 (no extents), into
  directories with inline data or block maps, and to block-mapped files' contents.
  Also refused: htree index nodes that are full (more than about 500 leaf blocks of names).
  Inline-data files are moved out to extents when written.
- **Format:** no flex_bg or resize_inode. Inode tables past group 0 are left lazy, as
  mke2fs's `lazy_itable_init` leaves them.
- **Shrink:** by whole block groups. Without `:move`, the groups cut off must be empty.
  With `:move t`, file blocks, extent-tree blocks, xattr blocks and the journal are moved
  inside the new size and inodes are renumbered, their directory entries rewritten. Every step is a
  journalled transaction: file moves of a few thousand blocks, renumbering 64 inodes at a time,
  the journal's own move (committed through the old journal, inode 8 written home last), and
  the final cut. Crashes at 59 points through a shrink of 19,000 writes (spread evenly, and
  dense through the journal move and the cut) each left a filesystem e2fsck found clean, with
  the same tree. Refused: block-mapped files and
  reserved inodes past the cut, inline-data directories that would be renumbered, meta_bg,
  a journal needing recovery, and a non-empty orphan list. The resize inode is dropped when
  the descriptor table shrinks or a dropped group held a backup.

## Requirements

Common Lisp, standard library only. Tested on SBCL and on Modus. Load it through ASDF
(`fs-ext4.asd`), or `load` the files of `lib/` in the asd's order.

## Tests

```sh
bin/test
# fs-ext4: 322 checks passed
```

`bin/test` runs `(asdf:test-system "fs-ext4")`, which is `test/offline-test.lisp`. It
formats filesystems in memory (1 KB and 4 KB blocks; with and without metadata_csum,
64bit, and the journal) and runs every operation on them. It then reads them back cold
and checks them with a small built-in fsck. Then it cuts operations at every write
and flush, replays, and checks for the before or after state. It needs no host tools.
Run it on another Lisp with `LISP=modus bin/test`.

The oracles in `test/` check against e2fsprogs (`mke2fs`, `e2fsck`, `debugfs`), and
run on `$LISP`:

| Runner | Checks |
|---|---|
| `test/run-oracle.sh` | reads 10 `mke2fs -d` layouts back whole |
| `test/run-journal.sh` | journal recovery in memory, against `e2fsck -E journal_only` |
| `test/run-write.sh` | writes on 9 layouts, `e2fsck -fn` clean and `debugfs` reading every byte; journal replay byte-identical to e2fsck's |
| `test/run-ops.sh` | random operations against Linux's results (`test/model.py`), and crashes at every Nth write or flush, recovered by e2fsck and by `ext4-replay-journal` |
| `test/run-format.sh` | `ext4-format` images checked by `e2fsck -fn` and `dumpe2fs`, then written to |
| `test/run-shrink.sh` | shrinks, and the refusals |
| `test/shrink-move.lisp`, `test/shrink-crash.lisp` | a moving shrink of an image; and one cut off at a chosen write, for e2fsck to judge |

The filesystems `ext4-format` makes have also been mounted by Linux 6.18 (in QEMU):
listed, written, unmounted, and still checked clean afterwards. A journal left by a
crash mid-commit was replayed by the kernel to the same tree as `ext4-replay-journal`'s.
Moving shrinks of kernel-filled images (3 GB 4K blocks with flex_bg, resize_inode and
xattrs, 24 groups to 3; 1 GB 1K blocks, 128 groups to 29 with 2,433 inodes renumbered)
mounted afterwards with the same listing, contents and xattrs, and e2fsck clean.

`tools/disk.lisp` is a command line over a disk or image (`info`, `replay`, `plan`,
`shrink` (both with `--move`), `cat`, `put`, `ls`, `mkdir`, `rm`, `mv`, `ln`, `format`, and MBR edits; `PART=0`
for an image holding just a filesystem).

## License

MIT. See `LICENSE`.
