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

  $ dune build probe && cat _build/default/probe
  true

2. A scoped package `(dir app)` declaring `(depends logs)` can still resolve
and run `logs-tool` installed by `logs`:

  $ dune build app/out && cat _build/default/app/out
  from-logs-tool

3. A scoped package `(dir ws)` whose own package declares a `:with-test`
dependency on `logs` (which depends back on `ws`) must not cycle when a rule
in `ws/` looks up a binary such as `sh`:

  $ mkdir scoped_case
  $ cd scoped_case
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws) (dir ws) (depends (logs :with-test)))
  > EOF
  $ mkdir ws
  $ cat > ws/dune <<'EOF'
  > (rule
  >  (target data)
  >  (action (with-stdout-to %{target} (run sh -c "echo scoped-ws-data"))))
  > (install (package ws) (section share) (files data))
  > EOF
  $ make_lockdir
  $ make_lockpkg logs <<'EOF'
  > (version 1)
  > (depends ws)
  > (build
  >  (system "mkdir -p %{share}/logs && cp %{pkg:ws:share}/data %{share}/logs/"))
  > EOF
  $ dune build _build/_private/default/.pkg/logs/target 2>&1 | censor
  Error: Dependency cycle between:
     _build/_private/default/.packages/$DIGEST/share/ws/data
  -> _build/_private/default/.pkg/logs/target/cookie
  -> Loading the binaries of logs, ws in the lock directory for "default"
  -> looking up binary "sh" in context "default"
  -> _build/default/ws/data
  -> _build/_private/default/.packages/$DIGEST/share/ws/data
  -> required by _build/_private/default/.pkg/logs/target
  [1]
  $ cat _build/_private/default/.pkg/logs/target/share/logs/data
  cat: _build/_private/default/.pkg/logs/target/share/logs/data: No such file or directory
  [1]
