Like visibility-reverse-deps.t, but the lookup is of [melc] while generating
a melange library's rules, and the locked package is built by dune or by its
recipe.

  $ unset DUNE_SANDBOX
  $ mkdir _mylock
  $ (cd _mylock && make_dune_project_with_package 3.25 mylock)
  $ echo '(executable (public_name melc) (libraries myws))' > _mylock/dune
  $ echo 'let () = print_endline Myws.x' > _mylock/melc.ml

  $ mkdir -p native/src
  $ (cd native && make_melange_project 3.26 1.0)
  $ echo '(package (name myws) (dir src) (depends (mylock :with-test)))' \
  >   >> native/dune-project
  $ echo '(library (public_name myws) (modes byte melange))' > native/src/dune
  $ echo 'let x = "hello"' > native/src/myws.ml
  $ cp -R native opaque
  $ make_backend_lockdirs mylock "$PWD/_mylock"
  $ echo '(depends myws)' >> native/dune.lock/mylock.pkg
  $ echo '(depends myws)' >> opaque/dune.lock/mylock.pkg

  $ (cd native && dune build @src/all)
  $ test -e native/_build/default/.pkg/mylock || echo not built
  not built
  $ (cd opaque && dune build @src/all)
  $ test -e opaque/_build/default/.pkg/mylock || echo not built
  not built
