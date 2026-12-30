Workspace code in no package uses a library of a locked package whose
dependencies reach a workspace package: [top] needs [mid], which needs the
workspace's [cfg]. In turn, [cfg] uses the locked [leaf]. The locked packages
are built by dune or by their recipes.

  $ mkdir _leaf _mid _top native opaque
  $ (cd _leaf && make_dune_project_with_package 3.25 leaf)
  $ echo '(library (public_name leaf))' > _leaf/dune
  $ echo 'let x = "leaf"' > _leaf/leaf.ml
  $ (cd _mid && make_dune_project_with_package 3.25 mid)
  $ echo '(library (public_name mid) (libraries cfg))' > _mid/dune
  $ echo 'let x = Cfg.x ^ " via mid"' > _mid/mid.ml
  $ (cd _top && make_dune_project_with_package 3.25 top)
  $ echo '(library (public_name top) (libraries mid))' > _top/dune
  $ echo 'let x = Mid.x ^ " via top"' > _top/top.ml
  $ make_backend_lockdirs leaf "$PWD/_leaf"
  $ make_backend_lockdirs mid "$PWD/_mid"
  $ make_backend_lockdirs top "$PWD/_top"
  $ for b in native opaque; do
  >   echo '(depends cfg)' >> $b/dune.lock/mid.pkg
  >   echo '(depends mid)' >> $b/dune.lock/top.pkg
  > done

  $ setup() (
  >   cd $1
  >   mkdir -p cfg bin
  >   make_dune_project 3.26
  >   echo '(package (name cfg) (dir cfg) (depends leaf))' >> dune-project
  >   echo '(package (name app) (depends top))' >> dune-project
  >   echo '(library (public_name cfg) (libraries leaf))' > cfg/dune
  >   echo 'let x = Leaf.x ^ " via cfg"' > cfg/cfg.ml
  >   echo '(executable (name app) (libraries top))' > bin/dune
  >   echo 'let () = print_endline Top.x' > bin/app.ml
  >   dune build ./bin/app.exe 2>&1 | head -20
  >   test -e _build/default/bin/app.exe && _build/default/bin/app.exe
  > )
  $ setup native
  leaf via cfg via mid via top
  $ setup opaque
  leaf via cfg via mid via top

A package-owned executable alternates between workspace and locked packages:
client -> mid -> cfg -> leaf. Edit the workspace library without relocking,
then change its inferred interface in a running watch server.

  $ check_edits() (
  >   cd "$1"
  >   mkdir client
  >   echo '(package (name client) (dir client) (depends mid))' >> dune-project
  >   echo '(executable (name main) (libraries mid))' > client/dune
  >   echo 'let () = print_endline Mid.x' > client/main.ml
  >   dune exec ./client/main.exe
  >   echo 'let x = Leaf.x ^ " via edited cfg"' > cfg/cfg.ml
  >   dune exec ./client/main.exe
  >   start_dune
  >   trap stop_dune_quiet EXIT
  >   dune rpc build --wait client/main.exe || return
  >   wait_for_watch_build_summary 1 || return
  >   cat > cfg/cfg.ml <<'EOF'
  > let prefix = Leaf.x
  > let x = prefix ^ " via watched cfg"
  > EOF
  >   dune rpc flush-file-watcher --wait || return
  >   dune rpc build --wait client/main.exe || return
  >   wait_for_watch_build_summary 2 || return
  >   _build/default/client/main.exe
  > )
  $ check_edits native
  leaf via cfg via mid
  leaf via edited cfg via mid
  Success
  Success
  leaf via watched cfg via mid
  $ check_edits opaque
  leaf via cfg via mid
  leaf via edited cfg via mid
  Success
  Success
  leaf via watched cfg via mid

A library named after its locked package is found by name. One named
otherwise is only found by scanning the opaque packages, and the scan skips
a package that reaches the workspace:

  $ cd opaque
  $ make_lockpkg second <<'EOF'
  > (version 1.0)
  > (depends cfg)
  > (build
  >  (progn
  >   (write-file META "")
  >   (write-file second.install "lib_root: [ \"META\" {\"mismatch/META\"} ]")))
  > EOF
  $ echo '(executable (name app) (libraries mismatch))' > bin/dune
  $ echo 'let () = print_endline Mismatch.v' > bin/app.ml
  $ dune build ./bin/app.exe 2>&1 | head -20
  File "bin/dune", line 1, characters 34-42:
  1 | (executable (name app) (libraries mismatch))
                                        ^^^^^^^^
  Error: Library "mismatch" not found.
  -> required by _build/default/bin/.app.eobjs/native/dune__exe__App.cmx
  -> required by _build/default/bin/app.exe
  [1]
