Check that if the user tampers with the lockdir in a way that invalidates the
package graph then it's caught when loading the lockdir.

  $ make_lockdir
  $ make_lockpkg a <<EOF
  > (version 0.0.1)
  > (depends b)
  > EOF
  $ make_lockpkg b <<EOF
  > (version 0.0.1)
  > (depends c)
  > EOF
  $ make_lockpkg c <<EOF
  > (version 0.0.1)
  > (depends a)
  > EOF

  $ dune describe pkg lock
  Contents of dune.lock:
  - a.0.0.1
  - b.0.0.1
  - c.0.0.1

  $ make_lockpkg c <<EOF
  > (version 0.0.1)
  > (depends a d)
  > EOF

  $ dune describe pkg lock
  File "dune.lock/c.pkg", line 2, characters 11-12:
  The package "c" depends on the package "d", but "d" does not appear in the
  lockdir dune.lock.
  Error: At least one package dependency is itself not present as a package in
  the lockdir dune.lock.
  Hint: This could indicate that the lockdir is corrupted. Delete it and then
  regenerate it by running: 'dune pkg lock'
  [1]

  $ rm ${source_lock_dir}/a.pkg

  $ dune describe pkg lock
  File "dune.lock/c.pkg", line 2, characters 9-10:
  The package "c" depends on the package "a", but "a" does not appear in the
  lockdir dune.lock.
  File "dune.lock/c.pkg", line 2, characters 11-12:
  The package "c" depends on the package "d", but "d" does not appear in the
  lockdir dune.lock.
  Error: At least one package dependency is itself not present as a package in
  the lockdir dune.lock.
  Hint: This could indicate that the lockdir is corrupted. Delete it and then
  regenerate it by running: 'dune pkg lock'
  [1]

Checking workspace dependencies needs only names, not solver metadata.

  $ make_dune_project 3.26
  $ cat > a.opam <<EOF
  > opam-version: "2.0"
  > conflicts: [ "z" {foo:installed} ]
  > EOF
  $ cp a.opam d.opam
  $ dune describe pkg lock
  Contents of dune.lock:
  - b.0.0.1
  - c.0.0.1

Lock directory selection should precede workspace package discovery.

  $ mkdir sub && cp dune-project a.opam sub/
  $ dune describe pkg lock unknown.lock
  Error: The following directories are not lock directories in this workspace:
  - unknown.lock
  This workspace contains the following lock directories:
  - dune.lock
  [1]

Neither a self-contained lockdir nor a missing lockfile needs workspace packages.

  $ make_lockpkg c <<EOF
  > (version 0.0.1)
  > EOF
  $ dune describe pkg lock
  Error: The package "a" is defined more than once:
  - sub/a.opam:1
  - a.opam:1
  [1]
  $ rm dune.lock/lock.dune
  $ dune describe pkg lock
  Error: The package "a" is defined more than once:
  - sub/a.opam:1
  - a.opam:1
  [1]
