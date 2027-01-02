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

  $ dune build @src-ext 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Path.extract_build_context_dir_exn", { t = External "/tmp" })
  [1]
  $ dune build @src-parent 2>&1 | sed '/^Raised at /,$d'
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

  $ dune build mypkg.install 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Path.Build.drop_build_context_exn", { t = "." })
  [1]
