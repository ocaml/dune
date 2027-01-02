Reproduce `Melange_rules.setup_runtime_assets_rules` crashing with an internal
`Code_error` (`Map.of_list_map_exn`) when multiple `runtime_deps` paths resolve
to the same directory target (either explicitly or via `glob_files`).

  $ cat > dune-project <<'EOF'
  > (lang dune 3.24)
  > (using melange 0.1)
  > EOF

  $ cat > main.ml <<'EOF'
  > let () = ()
  > EOF

Case 1: multiple explicit paths inside the same directory target

  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir some_dir))
  >  (action
  >   (bash "mkdir some_dir && echo a > some_dir/a.txt && echo b > some_dir/b.txt")))
  > 
  > (melange.emit
  >  (alias mel)
  >  (target output)
  >  (emit_stdlib false)
  >  (runtime_deps ./some_dir/a.txt ./some_dir/b.txt))
  > EOF

CR: `setup_runtime_assets_rules` maps each path independently to a `copy_dir`
rule for `output/some_dir` without deduplicating, crashing with a `Code_error`:

  $ dune build @mel 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Map.of_list_map_exn", { key = "default/output/some_dir" })
  [1]

Case 2: `(glob_files ./some_dir/*.txt)` matching multiple files inside the
directory target

  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir some_dir))
  >  (action
  >   (bash "mkdir some_dir && echo a > some_dir/a.txt && echo b > some_dir/b.txt")))
  > 
  > (melange.emit
  >  (alias mel)
  >  (target output)
  >  (emit_stdlib false)
  >  (runtime_deps (glob_files ./some_dir/*.txt)))
  > EOF

  $ dune build @mel 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Map.of_list_map_exn", { key = "default/output/some_dir" })
  [1]
