Exercise the `dune pkg validate-lockdir` command on portable lockdirs.

  $ mkrepo
  $ add_mock_repo_if_needed

Define some interdependent opam packages:
  $ make_lockdir_validation_packages

Define some local packages.
  $ make_lockdir_validation_project 3.20

Solve dependencies:
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - a.0.0.1
  - b.0.0.2
  - c.0.0.1
  - d.0.0.1
  - e.0.0.1

Validate the lockdir. This will succeed because dune generates valid lockdirs.
  $ dune pkg validate-lockdir

Remove a package from the lockdir.
  $ rm ${source_lock_dir}/a.0.0.1.pkg

Validate the lockdir. This time dune detects that a required lockfile is missing.
  $ dune pkg validate-lockdir
  Lockdir dune.lock does not contain a solution for local packages:
  File "dune-project", line 2, characters 0-47:
  Error: The dependencies of local package "foo" could not be satisfied from
  the lockdir:
  Package "a" is missing
  Hint: The lockdir no longer contains a solution for the local packages in
  this project. Regenerate the lockdir by running: 'dune pkg lock'
  Error: Some lockdirs do not contain solutions for local packages:
  - dune.lock
  [1]

Unrelated files and directories are ignored. Versioned-looking files nested
within an overlay are not lock manifests.

  $ dune pkg lock >/dev/null 2>&1
  $ touch dune.lock/notes.1.files dune.lock/.files
  $ mkdir dune.lock/backup.1.pkg dune.lock/.1.files dune.lock/notes..files
  $ mkdir dune.lock/2024.12.files 'dune.lock/notes.1!.files'
  $ mkdir dune.lock/a.0.0.1.files
  $ echo overlay >dune.lock/a.0.0.1.files/revision.1.pkg
  $ dune pkg validate-lockdir
  $ dune build _build/_private/default/.lock/dune.lock
  Error: Don't know how to build _build/_private/default/.lock/dune.lock
  [1]
