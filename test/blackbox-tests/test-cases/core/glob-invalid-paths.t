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

  $ dune build @slash
  File "dune", line 3, characters 19-24:
  3 |  (deps (glob_files tree/))
                         ^^^^^
  Error: Invalid glob "tree/": missing filename pattern.
  [1]

  $ dune build @empty
  File "dune", line 7, characters 19-21:
  7 |  (deps (glob_files ""))
                         ^^
  Error: Invalid glob "": missing filename pattern.
  [1]

  $ dune build @parent
  Error: _build is an internal directory reserved by Dune.
  -> required by { dir = In_build_dir "."
     ; predicate = Element (Glob "*.txt")
     ; only_generated_files = false
     }
  -> required by alias parent in dune:9
  [1]
