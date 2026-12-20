The package graph client -> mid -> cfg -> leaf alternates between workspace
and locked packages. Although there is no back-edge, looking up the libraries
of the workspace provider can require building its locked consumer.

  $ mkdir _leaf _mid cfg client
  $ (cd _leaf && make_dune_project_with_package 3.25 leaf)
  $ echo '(library (public_name leaf))' > _leaf/dune
  $ echo 'let x = "leaf"' > _leaf/leaf.ml
  $ (cd _mid && make_dune_project_with_package 3.25 mid)
  $ echo '(library (public_name mid) (libraries cfg))' > _mid/dune
  $ echo 'let x = Cfg.x ^ " via mid"' > _mid/mid.ml
  $ make_lockdir
  $ for pkg in leaf mid; do
  >   make_lockpkg "$pkg" <<EOF
  > (version 0.0.1)
  > (source (copy "$PWD/_$pkg"))
  > (dune)
  > EOF
  > done
  $ echo '(depends cfg)' >> dune.lock/mid.pkg

  $ make_dune_project 3.26
  $ echo '(package (name cfg) (dir cfg) (depends leaf))' >> dune-project
  $ echo '(package (name client) (dir client) (depends mid))' >> dune-project
  $ echo '(library (public_name cfg) (libraries leaf))' > cfg/dune
  $ echo 'let x = Leaf.x ^ " via cfg"' > cfg/cfg.ml
  $ echo '(executable (name main) (libraries mid))' > client/dune
  $ echo 'let () = print_endline Mid.x' > client/main.ml
  $ dune exec ./client/main.exe 2>&1 | censor
  Error: Dependency cycle between:
     _build/_private/default/.pkg/mid/target
  -> library "cfg" in _build/default/cfg
  -> _build/default/META.cfg
  -> _build/_private/default/.packages/$DIGEST/lib/cfg/META
  -> _build/_private/default/.pkg/mid/target
  [1]
