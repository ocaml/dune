#!/bin/sh

# Update vendored stripped-down libgit2 (local ODB/tree/commit/ref/config
# core + bundled zlib inflate-only, zero external dependencies).
#
# Usage:
#   ./update-libgit2.sh [path-to-libgit2-source]

set -eu

VERSION=v1.9.2
SCRIPT_DIR="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
DST="${DST:-$SCRIPT_DIR/libgit2}"
PATCH="$SCRIPT_DIR/libgit2.patch"

if [ "${1:-}" != "" ]; then
  SRC="$1"
else
  TMP="$(mktemp -d)"
  trap 'rm -rf "$TMP"' EXIT
  git clone --depth 1 --branch "$VERSION" https://github.com/libgit2/libgit2.git "$TMP/libgit2"
  SRC="$TMP/libgit2"
fi

python3 - "$SRC" "$DST" <<'EOF'
import os, shutil, sys

src_root, dst_root = sys.argv[1], sys.argv[2]

def copy_file(rel_src, rel_dst=None):
    if rel_dst is None:
        rel_dst = rel_src
    s = os.path.join(src_root, rel_src)
    d = os.path.join(dst_root, rel_dst)
    os.makedirs(os.path.dirname(d), exist_ok=True)
    shutil.copyfile(s, d)

copy_file("COPYING")

for root, dirs, files in os.walk(os.path.join(src_root, "include")):
    for fn in sorted(files):
        if fn.endswith(".h"):
            copy_file(os.path.relpath(os.path.join(root, fn), src_root))

zlib_files = [
    "LICENSE",
    "adler32.c", "crc32.c", "inffast.c", "inflate.c", "inftrees.c", "zutil.c",
    "crc32.h", "gzguts.h", "inffast.h", "inffixed.h", "inflate.h",
    "inftrees.h", "zconf.h", "zlib.h", "zutil.h",
]
for fn in zlib_files:
    copy_file("deps/zlib/" + fn)

util_dir = os.path.join(src_root, "src/util")
for fn in sorted(os.listdir(util_dir)):
    if fn.endswith(".h") or (
        fn.endswith(".c") and fn not in ("net.c", "date.c", "pqueue.c", "regexp.c")
    ):
        copy_file("src/util/" + fn)

for fn in ["stdalloc.c", "stdalloc.h", "failalloc.c", "failalloc.h", "debugalloc.h"]:
    copy_file("src/util/allocators/" + fn)

for fn in ["collisiondetect.c", "collisiondetect.h", "sha.h"]:
    copy_file("src/util/hash/" + fn)
for fn in ["sha1.c", "sha1.h", "ubc_check.c", "ubc_check.h"]:
    copy_file("src/util/hash/sha1dc/" + fn)

for fn in ["map.c", "posix.h", "pthread.h", "realpath.c"]:
    copy_file("src/util/unix/" + fn)

win32_dir = os.path.join(src_root, "src/util/win32")
for fn in sorted(os.listdir(win32_dir)):
    if (fn.endswith(".h") or fn.endswith(".c")) and fn not in (
        "process.c", "precompiled.c", "w32_leakcheck.c", "w32_leakcheck.h",
    ):
        copy_file("src/util/win32/" + fn)

lg2_dir = os.path.join(src_root, "src/libgit2")
for fn in sorted(os.listdir(lg2_dir)):
    if fn.endswith(".h"):
        copy_file("src/libgit2/" + fn)

lg2_keep = [
    "buf.c", "cache.c", "commit.c",
    "config.c", "config_cache.c", "config_file.c", "config_list.c",
    "config_parse.c", "config_snapshot.c",
    "delta.c", "libgit2.c", "mwindow.c",
    "object.c", "object_api.c", "odb.c", "odb_loose.c", "odb_pack.c",
    "oid.c", "pack.c", "parse.c", "path.c",
    "refdb.c", "refdb_fs.c", "refs.c", "repository.c",
    "revparse.c", "settings.c", "signature.c", "strarray.c", "sysdir.c", "tag.c",
    "tree.c",
]
for fn in lg2_keep:
    copy_file("src/libgit2/" + fn)
EOF

patch -p1 -d "$DST" < "$PATCH"

# Prune unreachable headers via transitive #include closure from kept .c files + include/git2.h
python3 - "$DST" <<'EOF'
import os, re, sys

dst_root = sys.argv[1]
include_dirs = [
    os.path.join(dst_root, "include"),
    os.path.join(dst_root, "src/libgit2"),
    os.path.join(dst_root, "src/util"),
    os.path.join(dst_root, "deps/zlib"),
]
inc_re = re.compile(r'^\s*#\s*include\s*[<"]([^">]+)[">]', re.M)
all_files = []
for dp, _, fns in os.walk(dst_root):
    for fn in fns:
        if fn.endswith((".c", ".h")):
            all_files.append(os.path.join(dp, fn))

seeds = [f for f in all_files if f.endswith(".c")]
seeds.append(os.path.join(dst_root, "include/git2.h"))

def resolve(cur_file, target):
    if target in ("git2/deprecated.h", "builtin.h"):
        return None
    cand = os.path.normpath(os.path.join(os.path.dirname(cur_file), target))
    if os.path.isfile(cand):
        return cand
    for d in include_dirs:
        cand = os.path.normpath(os.path.join(d, target))
        if os.path.isfile(cand):
            return cand
    return None

visited = set()
stack = list(seeds)
while stack:
    f = stack.pop()
    if f in visited:
        continue
    visited.add(f)
    with open(f, "r", errors="ignore") as fp:
        txt = fp.read()
    for m in inc_re.finditer(txt):
        t = resolve(f, m.group(1))
        if t and t not in visited:
            stack.append(t)

for f in all_files:
    if f.endswith(".h") and f not in visited:
        os.remove(f)
EOF
