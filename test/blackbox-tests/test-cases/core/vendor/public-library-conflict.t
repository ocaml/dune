A vendored public library conflicts with an installed copy of the same library,
even when building with -p. See #4070.

Install a library "bar", and a library "baz" that depends on it:

  $ mkdir -p external/bar external/baz
  $ (cd external && make_dune_project 3.0)
  $ (cd external/bar && make_dune_project_with_package 3.0 bar)
  $ echo '(library (public_name bar))' > external/bar/dune
  $ echo 'let message = "installed"' > external/bar/bar.ml
  $ (cd external/baz && make_dune_project_with_package 3.0 baz)
  $ echo '(library (public_name baz) (libraries bar))' > external/baz/dune
  $ echo 'let message = Bar.message' > external/baz/baz.ml
  $ (cd external && dune build --root . @install)
  $ (cd external && dune install --root . --prefix "$PWD/../prefix" 2>/dev/null)
  $ export OCAMLPATH="$PWD/prefix/lib"

The project "foo" vendors its own copy of "bar", and also uses "baz":

  $ mkdir -p foo/vendor/bar
  $ cd foo
  $ make_dune_project_with_package 3.0 foo
  $ (cd vendor/bar && make_dune_project_with_package 3.0 bar)
  $ echo '(library (public_name bar))' > vendor/bar/dune
  $ echo 'let message = "vendored"' > vendor/bar/bar.ml
  $ cat > dune <<EOF
  > (vendored_dirs vendor)
  > (executable (name foo) (libraries bar baz))
  > EOF
  $ cat > foo.ml <<EOF
  > let () = print_endline Bar.message; print_endline Baz.message
  > EOF

  $ dune build ./foo.exe
  Error: Conflict between the following libraries:
  - "bar" in _build/default/vendor/bar
  - "bar" in
    $TESTCASE_ROOT/prefix/lib/bar
    -> required by library "baz" in
       $TESTCASE_ROOT/prefix/lib/baz
  -> required by executable foo in dune:2
  -> required by _build/default/.foo.eobjs/native/dune__exe__Foo.cmx
  -> required by _build/default/foo.exe
  [1]

  $ dune build -p foo ./foo.exe
  Error: Conflict between the following libraries:
  - "bar" in _build/default/vendor/bar
  - "bar" in
    $TESTCASE_ROOT/prefix/lib/bar
    -> required by library "baz" in
       $TESTCASE_ROOT/prefix/lib/baz
  -> required by executable foo in dune:2
  -> required by _build/default/.foo.eobjs/native/dune__exe__Foo.cmx
  -> required by _build/default/foo.exe
  [1]

Without the vendored copy, the installed one is used:

  $ rm -r vendor
  $ dune exec -p foo ./foo.exe
  installed
  installed
