Like visibility-reverse-deps.t, but the lookup is of [melc] while generating
a melange library's rules, and the locked package is built by dune or by its
recipe.

  $ unset DUNE_SANDBOX
  $ mkdir _mylock native opaque
  $ (cd _mylock && make_dune_project_with_package 3.25 mylock)
  $ cat > _mylock/dune <<'EOF2'
  > (executable (public_name melc) (libraries myws))
  > EOF2
  $ echo 'let () = print_endline Myws.x' > _mylock/melc.ml
  $ make_backend_lockdirs mylock "$PWD/_mylock"
  $ for b in native opaque; do
  >   echo '(depends myws)' >> $b/dune.lock/mylock.pkg
  > done

  $ setup() (
  >   cd $1
  >   mkdir -p src
  >   make_dune_project 3.26
  >   cat >> dune-project <<'EOF2'
  > (using melange 1.0)
  > (package (name myws) (dir src) (depends (mylock :with-test)))
  > EOF2
  >   cat > src/dune <<'EOF2'
  > (library (public_name myws) (modes byte melange))
  > EOF2
  >   echo 'let x = "hello"' > src/myws.ml
  >   dune build @src/all 2>&1 | head -20
  >   test -e _build/default/.pkg/mylock || echo not built
  > )
  $ setup native
  not built
  $ setup opaque
  not built
