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

  $ build_pkg useexports
  variable: from config
  exported: from config

The environment of the project uses the variable too.

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (alias foo)
  >  (deps (env_var EXPORTED_X))
  >  (action (run sh -c "echo \"project: $EXPORTED_X\"")))
  > EOF
  $ dune build @foo
  project: from config

When the package writes another value, everything that uses it is rebuilt.

  $ dune_cmd subst 'from config' 'changed' < dune.lock/exports.pkg > exports.pkg
  $ mv exports.pkg dune.lock/exports.pkg
  $ build_pkg useexports
  variable: changed
  exported: changed
  $ dune build @foo
  project: changed
