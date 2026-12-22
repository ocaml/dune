When a locked package depends on a workspace package whose rule performs an
unscoped binary lookup (e.g. running `sh` in a directory without an exclusive
package), looking up all locked packages' binaries must not cycle through
building that locked package.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws))
  > (package (name app) (allow_empty) (dir app) (depends logs))
  > EOF

  $ cat > dune <<'EOF'
  > (rule
  >  (target data)
  >  (action (with-stdout-to %{target} (run sh -c "echo ws-data"))))
  > (install (package ws) (section share) (files data))
  > (rule
  >  (target probe)
  >  (action (with-stdout-to %{target} (echo %{bin-available:sh}))))
  > EOF

  $ mkdir app
  $ cat > app/dune <<'EOF'
  > (rule
  >  (target out)
  >  (action (with-stdout-to %{target} (run logs-tool))))
  > EOF

  $ make_lockdir
  $ make_lockpkg logs <<'EOF'
  > (version 1)
  > (depends ws)
  > (build
  >  (progn
  >   (system "\| cat > logs-tool <<'SH'
  >           "\| #!/bin/sh
  >           "\| echo from-logs-tool
  >           "\| SH
  >   )
  >   (system "chmod +x logs-tool")
  >   (system "echo 'bin: [ \"logs-tool\" ]' > logs.install")))
  > EOF

1. An unscoped `%{bin-available:sh}` lookup succeeds without cycling:

  $ dune build probe 2>&1 | censor && cat _build/default/probe
  Error: Dependency cycle between:
     Loading the binaries of all packages in the lock directory for "default"
  -> looking up binary "sh" in context "default"
  -> _build/default/data
  -> _build/_private/default/.packages/$DIGEST/share/ws/data
  -> _build/_private/default/.pkg/logs/target/cookie
  -> Loading the binaries of all packages in the lock directory for "default"
  -> required by looking up binary "sh" in context "default"
  -> required by %{bin-available:sh} at dune:7
  -> required by _build/default/probe
  [1]

2. A scoped package `(dir app)` declaring `(depends logs)` can still resolve
and run `logs-tool` installed by `logs`:

  $ dune build app/out 2>&1 | censor && cat _build/default/app/out
  Error: Dependency cycle between:
     _build/_private/default/.pkg/logs/target/cookie
  -> Loading the binaries of all packages in the lock directory for "default"
  -> looking up binary "sh" in context "default"
  -> _build/default/data
  -> _build/_private/default/.packages/$DIGEST/share/ws/data
  -> _build/_private/default/.pkg/logs/target/cookie
  -> required by Loading the binaries of app, logs in the lock directory for
     "default"
  -> required by looking up binary "logs-tool" in context "default"
  -> required by _build/default/app/out
  [1]
