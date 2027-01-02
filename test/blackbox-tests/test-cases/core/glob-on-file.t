Reproduce empty `File_selector` recording non-directory and nonexistent glob
directories as `empty_dirs` in `Dep.Fact.Files`.

  $ make_dune_project 3.24

  $ echo hello > foo

  $ cat > dune <<'EOF'
  > (rule
  >  (alias on-file)
  >  (deps (sandbox always) foo (glob_files foo/*))
  >  (action (bash "cat foo")))
  > 
  > (rule
  >  (alias on-missing)
  >  (deps (sandbox always) (glob_files nonexistent/*))
  >  (action (bash "test -d nonexistent && echo 'phantom dir created' || echo 'no dir'")))
  > EOF

CR: Because `Dep.Fact.Files.create` unconditionally adds the glob's directory
to `empty_dirs`, staging the sandbox fails when `foo` is a regular file:

  $ dune build @on-file
  File "dune", lines 1-4, characters 0-98:
  1 | (rule
  2 |  (alias on-file)
  3 |  (deps (sandbox always) foo (glob_files foo/*))
  4 |  (action (bash "cat foo")))
  Error: stat(_build/default/foo): No such file or directory
  [1]

CR: For a nonexistent directory, staging the sandbox creates a phantom empty
directory `nonexistent/`:

  $ dune build @on-missing
  phantom dir created
