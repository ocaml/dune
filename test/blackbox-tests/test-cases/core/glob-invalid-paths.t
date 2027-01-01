Invalid glob strings and root-escaping recursive globs should report a user
error instead of crashing with an internal Code_error.

  $ make_dune_project 3.16

  $ cat > dune <<'EOF'
  > (rule
  >  (alias slash)
  >  (deps (glob_files tree/))
  >  (action (echo "ok\n")))
  > (rule
  >  (alias empty)
  >  (deps (glob_files ""))
  >  (action (echo "ok\n")))
  > (rule
  >  (alias parent)
  >  (deps (glob_files_rec ../*.txt))
  >  (action (echo "ok\n")))
  > EOF

CR: Trailing-slash and empty glob strings crash with Code_error.

  $ dune build @slash 2>&1 | grep -F 'Filename.basename'
    ("Filename.basename did not return a suffix of the string",
  [1]

  $ dune build @empty 2>&1 | grep -F 'Filename.basename'
    ("Filename.basename did not return a suffix of the string",
  [1]

CR: Recursive glob in `..` at workspace root crashes with Code_error.

  $ dune build @parent 2>&1 | grep -F 'drop_build_context_exn'
    ("Path.Build.drop_build_context_exn", { t = "." })
  [1]
