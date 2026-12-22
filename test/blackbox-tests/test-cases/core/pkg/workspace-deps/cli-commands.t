CLI commands and workspace directory status with workspace-dep lockdirs:
- `dune describe pkg lock` succeeds when locked packages depend on workspace
packages.
- `dune pkg outdated` accepts workspace dependencies in the lockdir.
- Mixed `(depends myws missing_pkg)` accepts `myws` and rejects only
`missing_pkg`.
- Packages in `vendored_dirs` are recognised as workspace packages, while
packages in `data_only_dirs` are rejected.

  $ mkrepo
  $ mkpkg mylock 0.0.1 <<EOF
  > EOF

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name myws))
  > (package (name app) (depends mylock))
  > EOF

  $ mkdir -p vend/vendpkg data_only/datapkg
  $ cat > dune <<EOF
  > (vendored_dirs vend)
  > (data_only_dirs data_only)
  > EOF
  $ cat > vend/vendpkg/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name vendpkg))
  > EOF
  $ cat > data_only/datapkg/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name datapkg))
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends myws vendpkg)
  > EOF

1. `dune describe pkg lock` succeeds (both `myws` and `vendpkg` accepted):

  $ dune describe pkg lock
  Contents of dune.lock:
  - mylock.0.0.1

2. `dune pkg outdated` accepts workspace deps in the lockdir:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > EOF
  $ dune pkg outdated
  dune.lock is up to date.

3. Mixed `(depends myws missing_pkg)` rejects only `missing_pkg`:

  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends myws missing_pkg)
  > EOF
  $ dune describe pkg lock
  File "dune.lock/mylock.pkg", line 2, characters 14-25:
  The package "mylock" depends on the package "missing_pkg", but "missing_pkg"
  does not appear in the lockdir dune.lock.
  Error: At least one package dependency is itself not present as a package in
  the lockdir dune.lock.
  Hint: This could indicate that the lockdir is corrupted. Delete it and then
  regenerate it by running: 'dune pkg lock'
  [1]

4. A package inside `data_only_dirs` is not recognised as a workspace package:

  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends datapkg)
  > EOF
  $ dune describe pkg lock
  File "dune.lock/mylock.pkg", line 2, characters 9-16:
  The package "mylock" depends on the package "datapkg", but "datapkg" does not
  appear in the lockdir dune.lock.
  Error: At least one package dependency is itself not present as a package in
  the lockdir dune.lock.
  Hint: This could indicate that the lockdir is corrupted. Delete it and then
  regenerate it by running: 'dune pkg lock'
  [1]
