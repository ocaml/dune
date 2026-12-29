An exported variable can use what the build of its package wrote to its .config
file. In opam-repository, ocaml-env-msvc64 uses this to export where it found
Visual Studio.

  $ make_lockdir
  $ make_lockpkg exports <<'EOF'
  > (version 0.0.1)
  > (build
  >  (write-file exports.config
  >   "opam-version: \"2.0\"\nvariables { x: \"from config\" }"))
  > (exported_env (= EXPORTED_X %{pkg-self:x}))
  > EOF
  $ make_lockpkg useexports <<'EOF'
  > (version 0.0.1)
  > (depends exports)
  > (build
  >  (progn
  >   (run echo "variable: %{pkg:exports:x}")
  >   (run sh -c "echo \"exported: $EXPORTED_X\"")))
  > EOF

CR: The .config file isn't read, so the variable is reported as undefined. Both
lines should print "from config".

  $ build_pkg useexports
  File "dune.lock/exports.pkg", line 5, characters 28-41:
  5 | (exported_env (= EXPORTED_X %{pkg-self:x}))
                                  ^^^^^^^^^^^^^
  Error: Undefined package variable: x
  [1]

The environment of the project uses the variable too.

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (alias foo)
  >  (action (run sh -c "echo \"project: $EXPORTED_X\"")))
  > EOF
  $ dune build @foo
  File "dune.lock/exports.pkg", line 5, characters 28-41:
  5 | (exported_env (= EXPORTED_X %{pkg-self:x}))
                                  ^^^^^^^^^^^^^
  Error: Undefined package variable: x
  [1]
