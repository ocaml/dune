#!/usr/bin/env bash

# Update vendored stripped-down libgit2 (local ODB/tree/commit/ref/config
# core + bundled zlib inflate-only, zero external dependencies).
#
# Usage:
#   ./update-libgit2.sh [path-to-libgit2-source]

set -euo pipefail

VERSION=v1.9.2
SCRIPT_DIR="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
DST="${DST:-$SCRIPT_DIR/libgit2}"
PATCH="$SCRIPT_DIR/update-libgit2.patch"

if [ "${1:-}" != "" ]; then
  SRC="$1"
else
  TMP="$(mktemp -d)"
  trap 'rm -rf "$TMP"' EXIT
  git clone --depth 1 --branch "$VERSION" https://github.com/libgit2/libgit2.git "$TMP/libgit2"
  SRC="$TMP/libgit2"
fi

copy_file() {
  local rel="$1"
  mkdir -p "$DST/$(dirname "$rel")"
  cp "$SRC/$rel" "$DST/$rel"
}

# Remove previously vendored upstream files while preserving Dune-owned files.
if [ -d "$DST" ]; then
  find "$DST" -type f \
    ! -path "$DST/flags/*" \
    ! -name 'dune' \
    ! -name 'dune_git2_disabled.c' \
    ! -name 'git2_features.h' \
    ! -name 'empty.c' \
    -delete
fi

copy_file COPYING

while IFS= read -r f; do
  copy_file "$f"
done < <(cd "$SRC" && find include -type f -name '*.h' | sort)

for fn in \
  LICENSE \
  adler32.c inffast.c inflate.c inftrees.c zutil.c \
  gzguts.h inffast.h inffixed.h inflate.h \
  inftrees.h zconf.h zlib.h zutil.h
do
  copy_file "deps/zlib/$fn"
done

for f in "$SRC"/src/util/*.h; do
  copy_file "src/util/$(basename "$f")"
done
for fn in \
  alloc.c errors.c filebuf.c fs_path.c futils.c \
  hash.c pool.c posix.c rand.c runtime.c \
  sortedcache.c str.c thread.c tsort.c utf8.c \
  util.c vector.c wildmatch.c zstream.c
do
  copy_file "src/util/$fn"
done

for fn in stdalloc.c stdalloc.h failalloc.c failalloc.h debugalloc.h; do
  copy_file "src/util/allocators/$fn"
done

for fn in collisiondetect.c collisiondetect.h sha.h; do
  copy_file "src/util/hash/$fn"
done
for fn in sha1.c sha1.h ubc_check.c ubc_check.h; do
  copy_file "src/util/hash/sha1dc/$fn"
done

for fn in map.c posix.h pthread.h realpath.c; do
  copy_file "src/util/unix/$fn"
done

for f in "$SRC"/src/util/win32/*.h; do
  fn="$(basename "$f")"
  if [ "$fn" != "w32_leakcheck.h" ]; then
    copy_file "src/util/win32/$fn"
  fi
done
for fn in \
  dir.c error.c map.c path_w32.c posix_w32.c \
  thread.c utf-conv.c w32_buffer.c w32_util.c
do
  copy_file "src/util/win32/$fn"
done

for f in "$SRC"/src/libgit2/*.h; do
  copy_file "src/libgit2/$(basename "$f")"
done
for fn in \
  buf.c cache.c commit.c \
  config.c config_cache.c config_file.c config_list.c \
  config_parse.c config_snapshot.c \
  delta.c libgit2.c mwindow.c \
  object.c object_api.c odb.c odb_loose.c odb_pack.c \
  oid.c pack.c parse.c path.c \
  refdb.c refdb_fs.c refs.c repository.c \
  revparse.c settings.c signature.c strarray.c sysdir.c tag.c \
  tree.c
do
  copy_file "src/libgit2/$fn"
done

patch -p1 -d "$DST" < "$PATCH"

# Prune unreachable headers via transitive #include closure from kept .c files + include/git2.h.
DST_ABS="$(CDPATH= cd -- "$DST" && pwd)"
INCLUDE_DIRS=(
  "$DST_ABS/include"
  "$DST_ABS/src/libgit2"
  "$DST_ABS/src/util"
  "$DST_ABS/deps/zlib"
)

resolve_include() {
  local cur_dir="$1"
  local target="$2"
  if [ "$target" = "git2/deprecated.h" ] || [ "$target" = "builtin.h" ]; then
    return 1
  fi
  local dir cand
  for dir in "$cur_dir" "${INCLUDE_DIRS[@]}"; do
    cand="$dir/$target"
    if [ -f "$cand" ]; then
      printf '%s/%s\n' "$(CDPATH= cd -- "$(dirname -- "$cand")" && pwd)" "$(basename -- "$cand")"
      return 0
    fi
  done
  return 1
}

NL=$'\n'
visited="$NL"
queue=()

while IFS= read -r f; do
  queue+=("$f")
done < <(find "$DST_ABS" -type f -name '*.c' | sort)
queue+=("$DST_ABS/include/git2.h")

idx=0
while [ "$idx" -lt "${#queue[@]}" ]; do
  cur="${queue[$idx]}"
  idx=$((idx + 1))
  case "$visited" in
    *"$NL$cur$NL"*) continue ;;
  esac
  visited="$visited$cur$NL"
  cur_dir="$(dirname -- "$cur")"
  while IFS= read -r target; do
    if resolved="$(resolve_include "$cur_dir" "$target")"; then
      case "$visited" in
        *"$NL$resolved$NL"*) ;;
        *) queue+=("$resolved") ;;
      esac
    fi
  done < <(sed -nE 's/^[[:space:]]*#[[:space:]]*include[[:space:]]*[<"]([^">]+)[">].*/\1/p' "$cur")
done

while IFS= read -r h; do
  case "$visited" in
    *"$NL$h$NL"*) ;;
    *) rm -f "$h" ;;
  esac
done < <(find "$DST_ABS" -type f -name '*.h')
