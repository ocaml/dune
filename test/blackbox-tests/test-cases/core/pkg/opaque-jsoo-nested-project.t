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
  $ make_dune_project 3.26
  $ echo '(package (name main) (dir .))' >> dune-project
  $ (cd web && make_dune_project 3.26)
  $ echo '(package (name web) (dir .) (depends foo))' >> web/dune-project
  $ echo '(executable (name main) (modes js) (libraries foo))' > web/dune
  $ echo 'let () = print_int Foo.value' > web/main.ml
  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (source (copy "$PWD/../_foo"))
  > (build (run dune build -p foo @install --promote-install-files))
  > EOF

  $ dune build web/main.bc.js
  $ cat _build/default/web/main.bc.js
  fake JS compiler
  $ find _build/default/.js -name '*.cma.js' | sort
  _build/default/.js/default/foo/foo.cma.js
  _build/default/.js/default/stdlib/stdlib.cma.js

