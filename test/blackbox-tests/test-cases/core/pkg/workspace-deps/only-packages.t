Building when a workspace dependency of a locked package is excluded by
`--only-packages` (`-p`) or `(enabled_if false)`:
- Building an unrelated `-p standalone` package should still succeed.
- Building `-p myws,app` (including the workspace dep) should succeed.
- Building `-p app` (excluding `myws`) or with `(package (name myws) (enabled_if false))`
should fail with a clear error instead of silently materializing an empty
workspace install layout.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name myws))
  > (package (name app) (depends mylock))
  > (package (name standalone))
  > EOF

  $ mkdir ws app standalone
  $ cat > ws/dune <<EOF
  > (install (section share) (package myws) (files marker.txt))
  > EOF
  $ echo "present" > ws/marker.txt

  $ cat > standalone/dune <<EOF
  > (executable (public_name standalone) (package standalone) (modes byte))
  > EOF
  $ cat > standalone/standalone.ml <<EOF
  > let () = print_endline "standalone-ok"
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends myws)
  > (build
  >  (system "if [ -f %{pkg:myws:share}/marker.txt ]; then echo found; else echo missing; fi > out.txt"))
  > (install
  >  (system "mkdir -p %{share}/mylock && cp out.txt %{share}/mylock/"))
  > EOF

  $ cat > app/dune <<EOF
  > (rule
  >  (alias check)
  >  (package app)
  >  (deps (package mylock))
  >  (action (echo "built\n")))
  > EOF

1. Unrelated `--only-packages=standalone` builds fine:

  $ dune build --only-packages=standalone

2. `--only-packages=myws,app` builds `mylock` with `myws` present:

  $ dune build --only-packages=myws,app @check
  built
  $ cat _build/_private/default/.pkg/mylock/target/share/mylock/out.txt
  found

3. `--only-packages=app` excludes `myws`; building `mylock` fails clearly:

  $ dune build --only-packages=app @check
  Error: Locked package "mylock" depends on workspace package "myws", which is
  disabled or excluded by --only-packages.
  -> required by _build/_private/default/.pkg/mylock/target
  -> required by alias app/check in app/dune:1
  [1]

4. `(enabled_if false)` on `myws`; building `mylock` also fails clearly:

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (package (name myws) (enabled_if false))
  > (package (name app) (depends mylock))
  > (package (name standalone))
  > EOF

  $ dune build _build/_private/default/.pkg/mylock/target
  Error: Locked package "mylock" depends on workspace package "myws", which is
  disabled or excluded by --only-packages.
  -> required by _build/_private/default/.pkg/mylock/target
  [1]
