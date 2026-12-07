Commands that load every selected lock directory skip missing ones and
handle unreadable ones according to their own error policy. Exercise
validate-lockdir and describe pkg list-locked-dependencies against a
workspace with one valid, one invalid and one missing lock directory.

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
    
