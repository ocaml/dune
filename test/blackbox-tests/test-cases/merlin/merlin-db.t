Tests for the experimental LMDB-backed Merlin configuration mode enabled via
(merlin_db enable) in dune-project.

  $ ocamlc_where="$(ocamlc -where)"
  $ export BUILD_PATH_PREFIX_MAP="/OCAMLC_WHERE=$ocamlc_where:$BUILD_PATH_PREFIX_MAP"
  $ root_dir="$PWD"

Helper to create a sample multi-library + executable workspace in a directory.
  $ setup_project() {
  >   dir="$1"
  >   toggle="$2"
  >   mkdir -p "$dir/shared" "$dir/lib_a/sub" "$dir/lib_b" "$dir/app"
  >   cat > "$dir/dune-project" <<EOF
  > (lang dune 3.26)
  > (merlin_db $toggle)
  > (package (name shared_pkg))
  > EOF
  >   cat > "$dir/shared/dune" <<EOF
  > (library
  >  (name shared)
  >  (public_name shared_pkg))
  > EOF
  >   cat > "$dir/shared/shared.ml" <<EOF
  > let v = 1
  > EOF
  >   cat > "$dir/shared/shared.mli" <<EOF
  > val v : int
  > EOF
  >   cat > "$dir/lib_a/dune" <<EOF
  > (include_subdirs unqualified)
  > (library
  >  (name lib_a)
  >  (libraries shared)
  >  (flags (:standard -w -32)))
  > EOF
  >   cat > "$dir/lib_a/a.ml" <<EOF
  > let x = Shared.v + Sub.y
  > EOF
  >   cat > "$dir/lib_a/sub/sub.ml" <<EOF
  > let y = 2
  > EOF
  >   cat > "$dir/lib_b/dune" <<EOF
  > (library
  >  (name lib_b)
  >  (libraries shared lib_a))
  > EOF
  >   cat > "$dir/lib_b/b.ml" <<EOF
  > let z = Lib_a.A.x + Shared.v
  > EOF
  >   cat > "$dir/app/dune" <<EOF
  > (executable
  >  (name main)
  >  (libraries lib_a lib_b))
  > EOF
  >   cat > "$dir/app/main.ml" <<EOF
  > let () = ignore Lib_b.B.z
  > EOF
  > }

1. Version gating: (merlin_db enable) requires Dune >= 3.26.

  $ mkdir version_check
  $ cat > version_check/dune-project <<EOF
  > (lang dune 3.25)
  > (merlin_db enable)
  > EOF
  $ dune build --root version_check @check
  Entering directory 'version_check'
  File "dune-project", line 2, characters 0-18:
  2 | (merlin_db enable)
      ^^^^^^^^^^^^^^^^^^
  Error: 'merlin_db' is only available since version 3.26 of the dune language.
  Please update your dune-project file to have (lang dune 3.26).
  Leaving directory 'version_check'
  [1]

2. Opt-in parity test: build the exact same project with (merlin_db disable)
and (merlin_db enable) and verify byte-for-byte identical Merlin output across
ocaml-merlin, dump-config (text and json), dump-dot-merlin, and
merlin_configurations.

  $ setup_project legacy disable
  $ setup_project lmdb enable

Before building in LMDB mode, queries report missing config cleanly.

  $ (cd lmdb && query_ocaml_merlin_pp "$PWD/app/main.ml")
  ((ERROR "No config found for file app/main.ml. Try calling 'dune build'."))
  $ (cd lmdb && dune ocaml dump-dot-merlin app)
  No merlin configuration found.
  $ (cd lmdb && dune ocaml merlin dump-config app)
  $ (cd lmdb && dune ocaml merlin dump-config --format=json app)
  []

Build both projects.

  $ (cd legacy && dune build @check)
  $ (cd lmdb && dune build @check)

Legacy mode creates .merlin-conf files and no _build/.merlin database.

  $ find legacy/_build -name '.merlin-conf' | sort
  legacy/_build/default/app/.merlin-conf
  legacy/_build/default/lib_a/.merlin-conf
  legacy/_build/default/lib_b/.merlin-conf
  legacy/_build/default/shared/.merlin-conf
  $ test ! -e legacy/_build/.merlin

LMDB mode creates _build/.merlin and zero .merlin-conf files or directories.

  $ find lmdb/_build -name '.merlin-conf'
  $ ls lmdb/_build/.merlin | sort
  data.mdb
  lock.mdb

Verify non-redundancy and at-most-1-entry invariants:
1 context, 1 ocaml indexes entry, 1 dialect entry, 3 distinct libs (shared,
lib_a, lib_b — even though shared is depended on by multiple stanzas), and 4
stanzas (shared, lib_a, lib_b, main).

  $ (cd lmdb && merlin_configurations --db-stats)
  { contexts = 1; indexes = 1; dialects = 1; libs = 3; stanzas = 4 }

Compare ocaml-merlin responses between legacy and LMDB for every file (including
include_subdirs and extensionless fallback).

  $ normalize_dir() {
  >   sed "s|$root_dir/$1|<PROJ>|g"
  > }

  $ for f in shared/shared.ml shared/shared.mli lib_a/a.ml lib_a/sub/sub.ml lib_a/a.custom.ml lib_b/b.ml app/main.ml; do
  >   (cd legacy && query_ocaml_merlin_pp "$PWD/$f") | normalize_dir legacy > legacy.out
  >   (cd lmdb && query_ocaml_merlin_pp "$PWD/$f") | normalize_dir lmdb > lmdb.out
  >   diff -u legacy.out lmdb.out || echo "MISMATCH on $f"
  > done

Compare dump-config (text and json) and dump-dot-merlin across every directory.

  $ for d in shared lib_a lib_b app; do
  >   (cd legacy && dune ocaml merlin dump-config "$d") | normalize_dir legacy > legacy.out
  >   (cd lmdb && dune ocaml merlin dump-config "$d") | normalize_dir lmdb > lmdb.out
  >   diff -u legacy.out lmdb.out || echo "MISMATCH dump-config text on $d"
  >   (cd legacy && dune ocaml merlin dump-config --format=json "$d") | normalize_dir legacy > legacy.out
  >   (cd lmdb && dune ocaml merlin dump-config --format=json "$d") | normalize_dir lmdb > lmdb.out
  >   diff -u legacy.out lmdb.out || echo "MISMATCH dump-config json on $d"
  >   (cd legacy && dune ocaml dump-dot-merlin "$d") | normalize_dir legacy > legacy.out
  >   (cd lmdb && dune ocaml dump-dot-merlin "$d") | normalize_dir lmdb > lmdb.out
  >   diff -u legacy.out lmdb.out || echo "MISMATCH dump-dot-merlin on $d"
  > done

Compare Processed.configurations (including client-side counterpart detection):
shared.ml has a real shared.mli counterpart; main.ml has only an implicit
generated empty .mli (not in source tree).

  $ (cd legacy && merlin_configurations _build/default/shared/.merlin-conf/lib-shared_pkg shared/shared.ml shared/shared.mli) > legacy.out
  $ (cd lmdb && merlin_configurations --db default shared lib-shared_pkg shared/shared.ml shared/shared.mli) > lmdb.out
  $ diff -u legacy.out lmdb.out
  $ cat lmdb.out
  shared/shared.ml: ocaml true impl shared/shared.mli
  shared/shared.mli: ocaml true intf shared/shared.ml

  $ (cd legacy && merlin_configurations _build/default/app/.merlin-conf/exe-main app/main.ml) > legacy.out
  $ (cd lmdb && merlin_configurations --db default app exe-main app/main.ml) > lmdb.out
  $ diff -u legacy.out lmdb.out
  $ cat lmdb.out
  app/main.ml: ocaml true impl -

3. Building a single artifact (without @check) populates the merlin DB via
with_lib_deps.

  $ rm -rf lmdb/_build
  $ (cd lmdb && dune build app/main.exe)
  $ find lmdb/_build -name '.merlin-conf'
  $ (cd lmdb && merlin_configurations --db-stats)
  { contexts = 1; indexes = 1; dialects = 1; libs = 3; stanzas = 4 }
  $ (cd lmdb && query_ocaml_merlin_pp "$PWD/app/main.ml") | grep UNIT_NAME
   (UNIT_NAME dune__exe__Main)

4. Incremental rebuilds overwrite entries in-place (counts stay bounded) and
updated flags / new modules are immediately visible.

  $ cat > lmdb/lib_a/dune <<EOF
  > (include_subdirs unqualified)
  > (library
  >  (name lib_a)
  >  (libraries shared)
  >  (flags (:standard -w -32 -g)))
  > EOF
  $ cat > lmdb/lib_a/extra.ml <<EOF
  > let extra = 42
  > EOF
  $ (cd lmdb && dune build @check)
  $ (cd lmdb && merlin_configurations --db-stats)
  { contexts = 1; indexes = 1; dialects = 1; libs = 3; stanzas = 4 }
  $ (cd lmdb && query_ocaml_merlin_pp "$PWD/lib_a/extra.ml") | grep UNIT_NAME
   (UNIT_NAME lib_a__Extra)

5. Deleting a stanza leaves a harmless stale entry; remaining stanzas continue
working cleanly.

  $ rm -rf lmdb/lib_b
  $ cat > lmdb/app/dune <<EOF
  > (executable
  >  (name main)
  >  (libraries lib_a))
  > EOF
  $ cat > lmdb/app/main.ml <<EOF
  > let () = ignore Lib_a.A.x
  > EOF
  $ (cd lmdb && dune build @check)
  $ (cd lmdb && query_ocaml_merlin_pp "$PWD/app/main.ml") | grep -E 'B .*lib_b|UNIT_NAME'
   (UNIT_NAME dune__exe__Main)

6. Single dune ocaml-merlin session handles multiple queries across stanzas.

  $ (cd lmdb && {
  >   f1="$PWD/shared/shared.ml"
  >   f2="$PWD/app/main.ml"
  >   printf '(4:File%d:%s)(4:File%d:%s)4:Halt' \
  >     "${#f1}" "$f1" "${#f2}" "$f2" | dune ocaml-merlin
  > }) | grep -o 'UNIT_NAME[0-9]*:[a-zA-Z0-9_]*'
  UNIT_NAME6:shared
  UNIT_NAME15:dune__exe__Main

7. Calling merlin commands from a subdirectory works identically.

  $ (cd lmdb/lib_a && query_ocaml_merlin_pp "$PWD/a.ml" --root ..) | grep UNIT_NAME
   (UNIT_NAME lib_a__A)
  $ (cd lmdb/lib_a && dune ocaml dump-dot-merlin --root ..) | grep -E '^S .*lib_a' | head -n 1
  S $TESTCASE_ROOT/lmdb/lib_a
  $ (cd lmdb/lib_a && dune ocaml merlin dump-config --root ..) | grep '^A:'
  A: _build/default/lib_a/a
  A: _build/default/lib_a/a.ml

8. Adding a new library updates workspace INDEX entries visible to existing
stanzas, and multi-executable stanzas occupy a single entry.

  $ mkdir -p lmdb/multi
  $ cat > lmdb/multi/dune <<EOF
  > (executables (names one two))
  > EOF
  $ cat > lmdb/multi/one.ml <<EOF
  > let () = ()
  > EOF
  $ cat > lmdb/multi/two.ml <<EOF
  > let () = ()
  > EOF
  $ (cd lmdb && dune build @check)
  $ (cd lmdb && query_ocaml_merlin_pp "$PWD/shared/shared.ml") | grep 'multi.*\.ocaml-index'
   (INDEX $TESTCASE_ROOT/lmdb/_build/default/multi/.one.eobjs/cctx.ocaml-index)
  $ (cd lmdb && query_ocaml_merlin_pp "$PWD/multi/one.ml") | grep UNIT_NAME
   (UNIT_NAME dune__exe__One)
  $ (cd lmdb && query_ocaml_merlin_pp "$PWD/multi/two.ml") | grep UNIT_NAME
   (UNIT_NAME dune__exe__Two)
