Workspace code in no package uses a library of a locked package whose
dependencies reach a workspace package: [top] needs [mid], which needs the
workspace's [cfg]. The locked packages are built by dune or by their recipes.

  $ mkdir _mid _top native opaque
  $ (cd _mid && make_dune_project_with_package 3.25 mid)
  $ cat > _mid/dune <<'EOF2'
  > (library (public_name mid) (libraries cfg))
  > EOF2
  $ echo 'let x = Cfg.x ^ " via mid"' > _mid/mid.ml
  $ (cd _top && make_dune_project_with_package 3.25 top)
  $ cat > _top/dune <<'EOF2'
  > (library (public_name top) (libraries mid))
  > EOF2
  $ echo 'let x = Mid.x ^ " via top"' > _top/top.ml
  $ for b in native opaque; do
  >   (cd $b &&
  >    make_lockdir &&
  >    make_dune_source_lockpkg $b mid "$PWD/../_mid" &&
  >    make_dune_source_lockpkg $b top "$PWD/../_top")
  >   echo '(depends cfg)' >> $b/dune.lock/mid.pkg
  >   echo '(depends mid)' >> $b/dune.lock/top.pkg
  > done

  $ setup() (
  >   cd $1
  >   mkdir -p cfg bin
  >   make_dune_project 3.26
  >   cat >> dune-project <<'EOF2'
  > (package (name cfg) (dir cfg))
  > (package (name app) (depends top))
  > EOF2
  >   cat > cfg/dune <<'EOF2'
  > (library (public_name cfg))
  > EOF2
  >   echo 'let x = "cfg"' > cfg/cfg.ml
  >   cat > bin/dune <<'EOF2'
  > (executable (name app) (libraries top))
  > EOF2
  >   echo 'let () = print_endline Top.x' > bin/app.ml
  >   dune build ./bin/app.exe 2>&1 | head -20
  >   test -e _build/default/bin/app.exe && _build/default/bin/app.exe
  > )
  $ setup native
  cfg via mid via top
  $ setup opaque
  cfg via mid via top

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
  $ cat > bin/dune <<'EOF'
  > (executable (name app) (libraries mismatch))
  > EOF
  $ echo 'let () = print_endline Mismatch.v' > bin/app.ml
  $ dune build ./bin/app.exe 2>&1 | head -20
  File "bin/dune", line 1, characters 34-42:
  1 | (executable (name app) (libraries mismatch))
                                        ^^^^^^^^
  Error: Library "mismatch" not found.
  -> required by _build/default/bin/.app.eobjs/native/dune__exe__App.cmx
  -> required by _build/default/bin/app.exe
  [1]
