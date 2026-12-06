Feature tests for (merlin_db enable): PPX / pp / preprocessor_deps, copy_files,
dialects, multi-context workspaces, and mixed legacy + LMDB multi-project
workspaces.

  $ ocamlc_where="$(ocamlc -where)"
  $ export BUILD_PATH_PREFIX_MAP="/OCAMLC_WHERE=$ocamlc_where:$BUILD_PATH_PREFIX_MAP"
  $ root_dir="$PWD"

1. Preprocessors (per-module pp action + preprocessor_deps), copy_files, and
custom dialects match legacy mode identically.

  $ setup_features() {
  >   dir="$1"
  >   toggle="$2"
  >   mkdir -p "$dir/src" "$dir/copied" "$dir/pp"
  >   cat > "$dir/dune-project" <<EOF
  > (lang dune 3.26)
  > (merlin_db $toggle)
  > (dialect
  >  (name custom)
  >  (implementation
  >   (extension mlc)
  >   (preprocess (run %{exe:../pp/pp.exe} %{input-file}))
  >   (merlin_reader myreader))
  >  (interface
  >   (extension mlic)
  >   (preprocess (run %{exe:../pp/pp.exe} %{input-file}))))
  > EOF
  >   cat > "$dir/pp/dune" <<EOF
  > (executable (name pp))
  > EOF
  >   cat > "$dir/pp/pp.ml" <<EOF
  > let () =
  >   let ic = open_in Sys.argv.(1) in
  >   let len = in_channel_length ic in
  >   let s = really_input_string ic len in
  >   close_in ic;
  >   print_string s
  > EOF
  >   cat > "$dir/copied/orig.ml" <<EOF
  > let from_copy = 1
  > EOF
  >   cat > "$dir/src/dep.txt" <<EOF
  > hello
  > EOF
  >   cat > "$dir/src/dune" <<EOF
  > (copy_files# ../copied/*.ml)
  > (library
  >  (name feat)
  >  (preprocess
  >   (per_module
  >    ((action (run %{exe:../pp/pp.exe} %{input-file})) a)))
  >  (preprocessor_deps dep.txt))
  > EOF
  >   cat > "$dir/src/a.ml" <<EOF
  > let a = Orig.from_copy
  > EOF
  >   cat > "$dir/src/b.mlc" <<EOF
  > let b = A.a
  > EOF
  > }

  $ setup_features feat_legacy disable
  $ setup_features feat_lmdb enable
  $ (cd feat_legacy && dune build @check)
  $ (cd feat_lmdb && dune build @check)

  $ normalize_dir() {
  >   sed "s|$root_dir/$1|<PROJ>|g"
  > }

  $ for f in src/a.ml src/b.mlc copied/orig.ml; do
  >   (cd feat_legacy && query_ocaml_merlin_pp "$PWD/$f") | normalize_dir feat_legacy > legacy.out
  >   (cd feat_lmdb && query_ocaml_merlin_pp "$PWD/$f") | normalize_dir feat_lmdb > lmdb.out
  >   diff -u legacy.out lmdb.out || echo "MISMATCH on $f"
  > done

Verify READER, SUFFIX, PPX_DEPS, and -pp are all present in LMDB output.

  $ (cd feat_lmdb && query_ocaml_merlin_pp "$PWD/src/a.ml") | normalize_dir feat_lmdb | grep -E 'SUFFIX|PPX_DEPS|USE_PPX_CACHE|-pp'
    (-pp <PROJ>/_build/default/pp/pp.exe))
   (SUFFIX ".mlc .mlc")
   (PPX_DEPS <PROJ>/_build/default/src/dep.txt)
   (USE_PPX_CACHE))

  $ (cd feat_lmdb && query_ocaml_merlin_pp "$PWD/src/b.mlc") | normalize_dir feat_lmdb | grep -E 'READER|SUFFIX'
   (SUFFIX ".mlc .mlc")
   (READER (myreader))

  $ (cd feat_lmdb && merlin_configurations --db-stats)
  { contexts = 1; indexes = 1; dialects = 1; libs = 1; stanzas = 2 }

2. Multi-context workspace with a single _build/.merlin database.

  $ mkdir multicontext
  $ cat > multicontext/dune-workspace <<EOF
  > (lang dune 3.26)
  > (context default)
  > (context (default (name alt) (generate_merlin_rules)))
  > EOF
  $ cat > multicontext/dune-project <<EOF
  > (lang dune 3.26)
  > (merlin_db enable)
  > EOF
  $ cat > multicontext/dune <<EOF
  > (library (name mlib))
  > EOF
  $ cat > multicontext/mlib.ml <<EOF
  > let x = 1
  > EOF
  $ (cd multicontext && dune build @check)
  $ find multicontext/_build -name '.merlin-conf'
  $ (cd multicontext && merlin_configurations --db-stats)
  { contexts = 2; indexes = 2; dialects = 1; libs = 2; stanzas = 2 }
  $ (cd multicontext && query_ocaml_merlin_pp "$PWD/mlib.ml") | grep '(B '
   (B $TESTCASE_ROOT/multicontext/_build/default/.mlib.objs/byte)
  $ (cd multicontext && query_ocaml_merlin_pp "$PWD/mlib.ml" --context alt) | grep '(B '
   (B $TESTCASE_ROOT/multicontext/_build/alt/.mlib.objs/byte)

3. Multi-project workspace: one project uses legacy .merlin-conf and a nested
subproject opts into (merlin_db enable). Both coexist cleanly.

  $ mkdir multiproject multiproject/sub
  $ cat > multiproject/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name rootlib))
  > EOF
  $ cat > multiproject/dune <<EOF
  > (library (name rootlib) (public_name rootlib))
  > EOF
  $ cat > multiproject/rootlib.ml <<EOF
  > let r = 1
  > EOF
  $ cat > multiproject/sub/dune-project <<EOF
  > (lang dune 3.26)
  > (merlin_db enable)
  > EOF
  $ cat > multiproject/sub/dune <<EOF
  > (library (name sublib) (libraries rootlib))
  > EOF
  $ cat > multiproject/sub/sublib.ml <<EOF
  > let s = Rootlib.r
  > EOF
  $ (cd multiproject && dune build @check)
  $ find multiproject/_build -name '.merlin-conf'
  multiproject/_build/default/.merlin-conf
  $ test -e multiproject/_build/.merlin/data.mdb
  $ (cd multiproject && merlin_configurations --db-stats)
  { contexts = 1; indexes = 1; dialects = 1; libs = 2; stanzas = 1 }
  $ (cd multiproject && query_ocaml_merlin_pp "$PWD/rootlib.ml") | grep UNIT_NAME
   (UNIT_NAME rootlib)
  $ (cd multiproject && query_ocaml_merlin_pp "$PWD/sub/sublib.ml") | grep -E 'B .*rootlib|UNIT_NAME'
   (B $TESTCASE_ROOT/multiproject/_build/default/.rootlib.objs/byte)
   (UNIT_NAME sublib)

4. Transitive hidden dependencies (implicit_transitive_deps false) and
include_subdirs qualified match legacy mode identically.

  $ setup_hidden() {
  >   dir="$1"
  >   toggle="$2"
  >   mkdir -p "$dir/a" "$dir/b" "$dir/c/sub"
  >   cat > "$dir/dune-project" <<EOF
  > (lang dune 3.26)
  > (implicit_transitive_deps false)
  > (merlin_db $toggle)
  > EOF
  >   cat > "$dir/a/dune" <<EOF
  > (library (name liba))
  > EOF
  >   cat > "$dir/a/liba.ml" <<EOF
  > type t = int
  > EOF
  >   cat > "$dir/b/dune" <<EOF
  > (library (name libb) (libraries liba))
  > EOF
  >   cat > "$dir/b/libb.ml" <<EOF
  > let make () : Liba.t = 1
  > EOF
  >   cat > "$dir/c/dune" <<EOF
  > (include_subdirs qualified)
  > (library (name libc) (libraries libb))
  > EOF
  >   cat > "$dir/c/sub/m.ml" <<EOF
  > let x = Libb.make ()
  > EOF
  > }

  $ setup_hidden hid_legacy disable
  $ setup_hidden hid_lmdb enable
  $ (cd hid_legacy && dune build @check)
  $ (cd hid_lmdb && dune build @check)
  $ (cd hid_legacy && query_ocaml_merlin_pp "$PWD/c/sub/m.ml") | normalize_dir hid_legacy > legacy.out
  $ (cd hid_lmdb && query_ocaml_merlin_pp "$PWD/c/sub/m.ml") | normalize_dir hid_lmdb > lmdb.out
  $ diff -u legacy.out lmdb.out
  $ (cd hid_lmdb && merlin_configurations --db-stats)
  { contexts = 1; indexes = 1; dialects = 1; libs = 3; stanzas = 3 }
