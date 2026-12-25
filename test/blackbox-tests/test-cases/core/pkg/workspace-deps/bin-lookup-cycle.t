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
  $ dune build _build/_private/default/.pkg/logs/target
  $ cat _build/_private/default/.pkg/logs/target/share/logs/data
  scoped-ws-data

4. Transitive `top -> logs -> ws` is also excluded from unscoped binary
lookup, while a self-contained sibling locked package `sibling` remains
discoverable via unscoped `%{bin-available:...}`:

  $ cd ..
  $ mkdir transitive_case
  $ cd transitive_case
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws))
  > EOF
  $ cat > dune <<'EOF'
  > (rule
  >  (target data)
  >  (action (with-stdout-to %{target} (run sh -c "echo ws-data"))))
  > (install (package ws) (section share) (files data))
  > (rule
  >  (target probe)
  >  (action
  >   (with-stdout-to %{target}
  >    (echo "sibling=%{bin-available:sibling-tool} top=%{bin-available:top-tool}\n"))))
  > EOF
  $ make_lockdir
  $ make_lockpkg sibling <<'EOF'
  > (version 1)
  > (build
  >  (progn
  >   (system "printf '#!/bin/sh\necho sibling\n' > sibling-tool && chmod +x sibling-tool")
  >   (system "echo 'bin: [ \"sibling-tool\" ]' > sibling.install")))
  > EOF
  $ make_lockpkg logs <<'EOF'
  > (version 1)
  > (depends ws)
  > EOF
  $ make_lockpkg top <<'EOF'
  > (version 1)
  > (depends logs)
  > (build
  >  (progn
  >   (system "printf '#!/bin/sh\necho top\n' > top-tool && chmod +x top-tool")
  >   (system "echo 'bin: [ \"top-tool\" ]' > top.install")))
  > EOF
  $ dune build probe && cat _build/default/probe
  sibling=true top=false

5. A package declaring both `logs` and the `ws` that `logs` depends on cannot
run `logs-tool`, although this is not a cycle:

  $ cd ..
  $ mkdir shared_dep_case
  $ cd shared_dep_case
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws) (allow_empty) (dir ws))
  > (package (name app) (allow_empty) (dir app) (depends ws logs))
  > EOF
  $ mkdir ws app
  $ cat > app/dune <<'EOF'
  > (rule (with-stdout-to out (run logs-tool)))
  > EOF
  $ make_lockdir
  $ make_lockpkg logs <<'EOF'
  > (version 1)
  > (depends ws)
  > (build
  >  (progn
  >   (system "printf '#!/bin/sh\necho from-logs-tool\n' > logs-tool && chmod +x logs-tool")
  >   (system "echo 'bin: [ \"logs-tool\" ]' > logs.install")))
  > EOF
  $ dune build app/out && cat _build/default/app/out
  File "app/dune", line 1, characters 31-40:
  1 | (rule (with-stdout-to out (run logs-tool)))
                                     ^^^^^^^^^
  Error: Program logs-tool not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "logs-tool" to this package
  [1]
