Reproduce `glob_files_rec` in the parent directory of a promoted directory
target failing on incremental builds when a promoted subdirectory is replaced.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir gen))
  >  (mode promote)
  >  (action
  >   (bash "mkdir -p gen/sub1 && echo v1 > gen/sub1/a.txt")))
  > 
  > (rule
  >  (alias list)
  >  (deps (glob_files_rec *.txt))
  >  (action (bash "echo %{deps}")))
  > EOF

First build promotes `gen/sub1/a.txt` to the source tree, so `@list` sees it:

  $ dune build gen
  $ dune build @list
  gen/sub1/a.txt

Now change the rule so `gen` produces `gen/sub2/b.txt` instead of
`gen/sub1/a.txt`.

CR: `glob_files_rec` reads the stale promoted `gen/sub1` directory from
`Source_tree` and evaluates the glob there, failing because the rule for `gen`
no longer produces `gen/sub1`:

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir gen))
  >  (mode promote)
  >  (action
  >   (bash "mkdir -p gen/sub2 && echo v2 > gen/sub2/b.txt")))
  > 
  > (rule
  >  (alias list)
  >  (deps (glob_files_rec *.txt))
  >  (action (bash "echo %{deps}")))
  > EOF

  $ dune build @list
  File "dune", lines 1-5, characters 0-110:
  1 | (rule
  2 |  (targets (dir gen))
  3 |  (mode promote)
  4 |  (action
  5 |   (bash "mkdir -p gen/sub2 && echo v2 > gen/sub2/b.txt")))
  Error: This rule defines a directory target "gen" that matches the requested
  path "gen/sub1" but the rule's action didn't produce it
  -> required by { dir = In_build_dir "default/gen/sub1"
     ; predicate = Element (Glob "*.txt")
     ; only_generated_files = false
     }
  -> required by alias list in dune:7
  [1]
