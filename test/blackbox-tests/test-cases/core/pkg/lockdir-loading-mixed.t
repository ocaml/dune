Commands that load every selected lock directory handle missing and
unreadable ones according to their own error policy. Exercise
validate-lockdir, describe pkg list-locked-dependencies, pkg outdated and
describe pkg lock against a workspace with valid, invalid and missing lock
directories.

  $ mkrepo
  $ mkpkg foo 1.0

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends foo))
  > EOF

  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (lock_dir
  >  (path good.lock)
  >  (repositories mock))
  > (lock_dir
  >  (path bad.lock)
  >  (repositories mock))
  > (lock_dir
  >  (path missing.lock)
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "$(default_repo_path)"))
  > EOF

  $ dune_pkg_lock_normalized good.lock bad.lock
  Solution for good.lock:
  - foo.1.0
  Solution for bad.lock:
  - foo.1.0

  $ echo garbage >> bad.lock/lock.dune

Validation reports the unreadable lock directory and fails. The valid and
missing lock directories produce no errors:

  $ dune pkg validate-lockdir --all
  Failed to parse lockdir bad.lock:
  File "bad.lock/lock.dune", line 21, characters 0-7:
  Error: S-expression of the form (<name> <values>...) expected
  
  Error: Some lockdirs do not contain solutions for local packages:
  - bad.lock
  [1]

Selecting only the valid and missing lock directories succeeds:

  $ dune pkg validate-lockdir good.lock missing.lock

Describe warns about the unreadable lock directory and lists dependencies
from the readable one:

  $ dune describe pkg list-locked-dependencies --all
  Warning: Failed to parse lockdir bad.lock:
  File "bad.lock/lock.dune", line 21, characters 0-7:
  Error: S-expression of the form (<name> <values>...) expected
  
  Dependencies of local packages locked in good.lock
  - Immediate dependencies of local package x.dev
    - foo.1.0
    

Outdated resolves repositories for each lock directory. Configure the
default dune.lock, which --all always selects, so it uses only the mock
repository instead of the default network repositories. Also add a second
unreadable lock directory:

  $ cp -r bad.lock bad2.lock
  $ cat >> dune-workspace <<EOF
  > (lock_dir
  >  (path dune.lock)
  >  (repositories mock))
  > (lock_dir
  >  (path bad2.lock)
  >  (repositories mock))
  > EOF

Outdated fails on missing and unreadable lock directories:

  $ dune pkg outdated good.lock missing.lock
  Error: missing.lock/lock.dune: No such file or directory
  [1]

  $ dune pkg outdated --all
  File "bad.lock/lock.dune", line 21, characters 0-7:
  21 | garbage
       ^^^^^^^
  Error: S-expression of the form (<name> <values>...) expected
  File "bad2.lock/lock.dune", line 21, characters 0-7:
  21 | garbage
       ^^^^^^^
  Error: S-expression of the form (<name> <values>...) expected
  Error: dune.lock/lock.dune: No such file or directory
  Error: missing.lock/lock.dune: No such file or directory
  [1]

Describe pkg lock also fails on missing and unreadable lock directories:

  $ dune describe pkg lock good.lock missing.lock
  Error: missing.lock/lock.dune: No such file or directory
  [1]

  $ dune describe pkg lock --all
  File "bad.lock/lock.dune", line 21, characters 0-7:
  21 | garbage
       ^^^^^^^
  Error: S-expression of the form (<name> <values>...) expected
  File "bad2.lock/lock.dune", line 21, characters 0-7:
  21 | garbage
       ^^^^^^^
  Error: S-expression of the form (<name> <values>...) expected
  Error: dune.lock/lock.dune: No such file or directory
  Error: missing.lock/lock.dune: No such file or directory
  [1]
