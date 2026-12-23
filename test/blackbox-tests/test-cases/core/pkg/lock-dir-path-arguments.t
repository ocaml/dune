Lock directory arguments are paths given on the command line, so they should
be resolved like the paths other commands take (see #12230).

  $ cat >dune-workspace <<EOF
  > (lang dune 3.8)
  > (lock_dir
  >  (path dune.lock)
  >  (unset_solver_vars arch os-distribution os os-family os-version sys-ocaml-version))
  > (lock_dir
  >  (path sub/dune.lock)
  >  (repositories)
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

An absolute path to the same lock directory works too:

  $ dune pkg print-solver-env "$PWD/sub/dune.lock"
  Solver environment for lock directory sub/dune.lock:
  - opam-version = 2.2.0
  - post = true
  - with-test = local
  - with-doc = none
  - with-dev-setup = local

`dune pkg lock` accepts an absolute build directory, and an absolute lock
directory as well:

  $ build_dir="$PWD/_other_build"
  $ dune pkg lock --build-dir "$build_dir" sub/dune.lock
  Solution for sub/dune.lock
  
  Dependencies common to all supported platforms:
  (none)
  $ dune pkg lock --build-dir "$build_dir" "$PWD/sub/dune.lock" 2>err
  $ head -n 1 err
  Solution for sub/dune.lock

Validation works too and finds nothing to report:

  $ dune pkg validate-lockdir "$PWD/sub/dune.lock"

A relative path given from a subdirectory is resolved from that subdirectory,
like other paths given on the command line:

  $ (cd sub &&
  >  unset INSIDE_DUNE &&
  >  dune pkg print-solver-env dune.lock)
  Solver environment for lock directory sub/dune.lock:
  - opam-version = 2.2.0
  - post = true
  - with-test = local
  - with-doc = none
  - with-dev-setup = local

An absolute path outside the workspace is reported as an error:

  $ dune pkg print-solver-env /tmp/does-not-exist.lock
  Error: Path is not a descendant of the workspace root.
  [1]
