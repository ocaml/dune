The JavaScript archive of an opaque locked library is shared by every
requester. It must be found even when the root directory belongs exclusively
to a package that does not depend on the library. Here the library is required
by a nested project whose package depends on it.

  $ mkdir _foo
  $ (cd _foo && make_dune_project_with_package 3.26 foo)
  $ echo '(library (public_name foo))' > _foo/dune
  $ echo 'let value = 42' > _foo/foo.ml

A fake compiler writes a marker to its output.

  $ make_fake_jsoo

  $ mkdir -p case/web
  $ cd case
  $ cat > dune-project <<'EOF2'
  > (lang dune 3.26)
  > (package (name main) (dir .))
  > EOF2
  $ cat > web/dune-project <<'EOF2'
  > (lang dune 3.26)
  > (package (name web) (dir .) (depends foo))
  > EOF2
  $ echo '(executable (name main) (modes js) (libraries foo))' > web/dune
  $ echo 'let () = print_int Foo.value' > web/main.ml
  $ make_lockdir
  $ make_dune_source_lockpkg opaque foo "$PWD/../_foo"

  $ dune build web/main.bc.js
  $ cat _build/default/web/main.bc.js
  fake JS compiler
  $ find _build/default/.js -name '*.cma.js' | sort
  _build/default/.js/default/.pkg/foo/foo/foo.cma.js
  _build/default/.js/default/stdlib/stdlib.cma.js

The same holds when the root directory belongs to no package but the library's
package depends on a workspace package. Its library is not named after it, so
it is only found by scanning opaque packages, and code in no package skips
those reaching the workspace.

  $ cd ..
  $ mkdir -p reach/cfg reach/web
  $ cd reach
  $ cat > dune-project <<'EOF2'
  > (lang dune 3.26)
  > (package (name cfg) (dir cfg))
  > (package (name web) (dir web) (depends second))
  > EOF2
  $ echo '(library (public_name cfg))' > cfg/dune
  $ echo 'let x = 1' > cfg/cfg.ml
  $ make_lockdir
  $ make_lockpkg second <<'EOF'
  > (version 1.0)
  > (depends cfg)
  > (build
  >  (progn
  >   (write-file mismatch.ml "let v = 42")
  >   (run ocamlc -a -o mismatch.cma mismatch.ml)
  >   (run ocamlopt -a -o mismatch.cmxa mismatch.ml)
  >   (write-file META "archive(byte) = \"mismatch.cma\"\narchive(native) = \"mismatch.cmxa\"\n")
  >   (write-file second.install "lib_root: [ \"META\" {\"mismatch/META\"} \"mismatch.cmi\" {\"mismatch/mismatch.cmi\"} \"mismatch.cma\" {\"mismatch/mismatch.cma\"} \"mismatch.cmx\" {\"mismatch/mismatch.cmx\"} \"mismatch.cmxa\" {\"mismatch/mismatch.cmxa\"} \"mismatch.a\" {\"mismatch/mismatch.a\"} ]")))
  > EOF
  $ cat > web/dune <<'EOF2'
  > (executable (name main) (modes js exe) (libraries mismatch))
  > EOF2
  $ echo 'let () = print_int Mismatch.v' > web/main.ml

  $ dune build web/main.exe
  $ dune build web/main.bc.js
  $ cat _build/default/web/main.bc.js
  fake JS compiler

The shared archives:

  $ find _build/default/.js -name '*.cma.js' | sort
  _build/default/.js/default/.pkg/second/mismatch/mismatch.cma.js
  _build/default/.js/default/stdlib/stdlib.cma.js
