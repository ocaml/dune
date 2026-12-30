#!/usr/bin/env bash

version=v1.15.4

set -e -o pipefail

TMP="$(mktemp -d)"
trap "rm -rf $TMP" EXIT

rm -rf sha
mkdir -p sha

(
    cd $TMP
    git clone https://github.com/djs55/ocaml-sha.git
    cd ocaml-sha
    git checkout $version
)

SRC=$TMP/ocaml-sha

cp -v $SRC/bitfn.h sha/
cp -v $SRC/sha256.{ml,mli,h} $SRC/sha256_stubs.c sha/
cp -v $SRC/sha512.{ml,mli,h} $SRC/sha512_stubs.c sha/

# Dune only hashes strings and files: the patch removes the rest of the
# interface, and what only it used. It also makes bitfn.h build with clang-cl.
# To change the vendored code, edit it, and write the differences of each
# file with upstream to the patch:
#
#   $ diff -u --label a/FILE --label b/FILE $SRC/FILE sha/FILE
patch -p1 -d sha < update-sha.patch

git checkout sha/dune
git checkout sha/flags
git add -A .
