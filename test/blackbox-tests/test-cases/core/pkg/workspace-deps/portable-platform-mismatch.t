In a portable lockdir, if package `a` is enabled on the current platform and
depends on locked package `b`, which is only enabled on a different platform,
Dune must not silently classify `b` as a workspace dependency.

  $ make_dune_project 3.26

  $ mkdir dune.lock
  $ cat > dune.lock/lock.dune <<EOF
  > (lang package 0.1)
  > (repositories (complete true))
  > (expanded_solver_variable_bindings
  >  (qualifiers with-test with-dev-setup))
  > (solved_for_platforms
  >  ((arch x86_64) (os linux))
  >  ((arch arm64) (os macos)))
  > EOF

  $ cat > dune.lock/b.0.0.1.pkg <<EOF
  > (version 0.0.1)
  > (enabled_on_platforms
  >  (only
  >   ((arch arm64) (os macos))))
  > EOF

  $ cat > dune.lock/a.0.0.1.pkg <<EOF
  > (version 0.0.1)
  > (depends (all_platforms (b)))
  > (build
  >  (all_platforms
  >   ((action
  >     (system "echo b_installed=%{pkg:b:installed} b_version=%{pkg:b:version} > out.txt")))))
  > (install
  >  (all_platforms
  >   (system "mkdir -p %{share}/a && cp out.txt %{share}/a/")))
  > EOF

  $ dune build _build/_private/default/.pkg/a/target
  File "dune.lock/a.0.0.1.pkg", line 2, characters 25-26:
  2 | (depends (all_platforms (b)))
                               ^
  Error: Package "a" depends on "b", which is not enabled on the current
  platform.
  [1]
