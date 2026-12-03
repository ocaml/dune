Set lock file per context.

TODO: versioning will be added once this feature is stable

  $ cat >dune-workspace <<EOF
  > (lang dune 3.21)
  > (context
  >  (default
  >   (lock_dir foo.lock)))
  > (context
  >  (default
  >   (name foo)
  >   (lock_dir bar.lock)))
  > EOF

  $ mkdir foo.lock
  $ cat >foo.lock/lock.dune <<EOF
  > (lang package 0.1)
  > (expanded_solver_variable_bindings
  >  (qualifiers with-test with-dev-setup))
  > EOF
  $ cat >foo.lock/test.pkg <<EOF
  > (version 0.0.1)
  > (build
  >  (system "echo 'building from %{context_name}\nversion: %{pkg:test:version}'"))
  > EOF

  $ mkdir bar.lock
  $ cat >bar.lock/lock.dune <<EOF
  > (lang package 0.1)
  > (expanded_solver_variable_bindings
  >  (qualifiers with-test with-dev-setup))
  > EOF
  $ cat >bar.lock/test.pkg <<EOF
  > (version 0.0.2)
  > (build
  >  (system "echo 'building from %{context_name}\nversion: %{pkg:test:version}'"))
  > EOF

Build both contexts

  $ dune build @@_build/default/pkg-install
  building from default
  version: 0.0.1

  $ dune build @@_build/foo/pkg-install
  building from foo
  version: 0.0.2

Package commands currently miss paths selected only by contexts.

  $ dune describe pkg lock foo.lock
  Error: The following directories are not lock directories in this workspace:
  - foo.lock
  This workspace contains the following lock directories:
  - dune.lock
  [1]
  $ dune pkg print-solver-env --all 2>&1 | grep '^Solver environment for'
  Solver environment for lock directory dune.lock:
