Merlin configuration for a library mounted from a lock directory. Its source
directories are in the mount (workspace libraries: merlin/src-dirs-of-deps.t).

  $ make_mounted_foo _source
  $ mkdir -p _source/lib bin
  $ (cd _source && make_dune_project_with_package 3.25 foo)
  $ echo '(library (public_name foo))' > _source/lib/dune
  $ echo 'let x = 1' > _source/lib/a.ml
  $ echo 'val x : int' > _source/lib/a.mli
  $ echo 'let y = A.x' > _source/lib/b.ml
  $ echo '(executable (name main) (libraries foo))' > bin/dune
  $ echo 'let () = print_int Foo.B.y' > bin/main.ml

Generator origins and missing Merlin configurations retain the mount's context:

  $ echo '(ocamllex lexer)' >> _source/lib/dune
  $ echo 'rule read = parse eof { () }' > _source/lib/lexer.mll
  $ dune describe workspace | grep '(ocamllex '
         (ocamllex _build/default/.pkg/foo/lib/lexer.mll)))
  $ mount=$pkg_root/foo
  $ echo "(File $mount/lib/a.ml)" | dune internal sexp-to-csexp |
  >   dune ocaml-merlin | dune internal sexp-pp --format=csexp
  ((ERROR "No config found for file _build/default/.pkg/foo/lib/a.ml. Try calling 'dune build'."))

The library through the mount:

  $ dune build $mount/lib/.merlin-conf/lib-foo 2>&1
  $ dune ocaml merlin dump-config --format=json $PWD/$mount/lib 2>&1 | jq_dune -r 'merlinEntry("A") | merlinConfigItemsNamed(["S"]) | .[1]' | sort -u
  $TESTCASE_ROOT/_build/default/.pkg/foo/lib

A workspace executable using the mounted library: the library's sources
must be listed so that definitions can be found.

  $ dune build bin/.merlin-conf/exe-main 2>&1
  $ dune ocaml merlin dump-config --format=json $PWD/bin 2>&1 | jq_dune -r 'merlinEntry("Main") | merlinConfigItemsNamed(["S"]) | .[1]' | sort -u
  $TESTCASE_ROOT/_build/default/.pkg/foo/lib
  $TESTCASE_ROOT/bin
