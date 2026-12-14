Lock directory arguments are paths given on the command line, so they should
be resolved like the paths other commands take (see #12230).

  $ cat >dune-workspace <<EOF
  > (lang dune 3.8)
  > (lock_dir
  >  (path dune.lock)
  >  (unset_solver_vars arch os-distribution os os-family os-version sys-ocaml-version))
  > (lock_dir
  >  (path sub/dune.lock)
  >  (unset_solver_vars arch os-distribution os os-family os-version sys-ocaml-version))
  > EOF
  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ mkdir sub

A relative path from the workspace root works:

  $ dune pkg print-solver-env sub/dune.lock
  Solver environment for lock directory sub/dune.lock:
  - opam-version = 2.2.0
  - post = true
  - with-test = local
  - with-doc = none
  - with-dev-setup = local

An absolute path to the same lock directory crashes:

  $ dune pkg print-solver-env "$PWD/sub/dune.lock" 2>&1 | grep "Internal error"
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  [1]

So do the other commands that take lock directories, even when the lock
directory exists:

  $ source_lock_dir=sub/dune.lock make_lockdir
  $ dune pkg validate-lockdir "$PWD/sub/dune.lock" 2>&1 | grep "Internal error"
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  [1]

A relative path given from a subdirectory is resolved from the workspace root
rather than from that subdirectory:

  $ (cd sub &&
  >  unset INSIDE_DUNE &&
  >  dune pkg print-solver-env dune.lock)
  Solver environment for lock directory dune.lock:
  - opam-version = 2.2.0
  - post = true
  - with-test = local
  - with-doc = none
  - with-dev-setup = local

An absolute path outside the workspace crashes too:

  $ dune pkg print-solver-env /tmp/does-not-exist.lock 2>&1 | grep "Internal error"
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  [1]
