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

An unused legacy overlay must not block fetching in the selected context.

  $ mkdir _git_source
  $ echo 'fetched source' >_git_source/payload
  $ git -C _git_source init --quiet
  $ git -C _git_source add payload
  $ git -C _git_source commit --quiet -m source
  $ cat >foo.lock/test.pkg <<EOF
  > (version 0.0.1)
  > (source (fetch (url "git+file://$PWD/_git_source")))
  > (build (run cat payload))
  > EOF
  $ mkdir bar.lock/test.0.0.2.files
  $ dune build @@_build/default/pkg-install
  fetched source

Outdated currently misses implicit enablement from the selected context's lock.

  $ mock_packages=_git_source/packages
  $ mkpkg test 0.0.2
  $ git -C _git_source add packages
  $ git -C _git_source commit --quiet -m repository
  $ git -C _git_source branch relocatable
  $ export GIT_CONFIG_GLOBAL="$PWD/gitconfig"
  $ for repo in ocaml/opam-repository ocaml-dune/opam-overlays ocaml-dune/opam-repository-relocatable; do
  >   git -C _git_source config --global --add "url.file://$PWD/_git_source.insteadOf" "https://github.com/$repo.git"
  > done
  $ make_package_project 3.21 test
  $ dune pkg outdated foo.lock
  Error: Package management is not enabled in this project.
  Hint: Create a lock directory with 'dune pkg lock' or add (pkg enabled) to
  your dune-workspace file.
  [1]
