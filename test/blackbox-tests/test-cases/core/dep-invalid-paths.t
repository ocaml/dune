External and root-escaping paths in `source_tree` dependencies and
`install (source_trees ...)` should report user errors instead of crashing with
an internal `Code_error`.

  $ make_dune_project_with_package 3.24 mypkg

  $ cat > dune <<'EOF'
  > (rule
  >  (alias src-ext)
  >  (deps (source_tree /tmp))
  >  (action (echo "ok\n")))
  > 
  > (rule
  >  (alias src-parent)
  >  (deps (source_tree ..))
  >  (action (echo "ok\n")))
  > EOF

  $ dune build @src-ext
  File "dune", line 3, characters 20-24:
  3 |  (deps (source_tree /tmp))
                          ^^^^
  Error: source_tree path /tmp must be inside the workspace.
  [1]
  $ dune build @src-parent
  File "dune", line 8, characters 20-22:
  8 |  (deps (source_tree ..))
                          ^^
  Error: path cannot escape the context root
  [1]

  $ cat > dune <<'EOF'
  > (install
  >  (section share)
  >  (package mypkg)
  >  (source_trees (.. as foo)))
  > EOF

  $ dune build mypkg.install
  File "dune", line 4, characters 16-18:
  4 |  (source_trees (.. as foo)))
                      ^^
  Error: Source tree path cannot escape the workspace.
  [1]
