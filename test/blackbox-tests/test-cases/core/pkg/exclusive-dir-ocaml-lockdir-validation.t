Record lock directory validation currently triggered when building pure OCaml
targets inside a (package (dir ...)) directory.

Ocaml_runtime_env.toolchain currently reads Super_context.context_env_by_dir,
which forces Expander.visible_packages and therefore Package_universe checks
even when no binary lookup or lock-directory package target is requested.

1. Unsatisfied local-to-local version constraint:

  $ mkdir -p local-constraint/dune.lock local-constraint/pkg_foo
  $ cat > local-constraint/dune-project <<EOF
  > (lang dune 3.21)
  > (package (name bar) (version 1.0))
  > (package (name foo) (dir pkg_foo) (depends (bar (= 2.0))))
  > EOF
  $ cat > local-constraint/dune.lock/lock.dune <<EOF
  > (lang package 0.1)
  > EOF
  $ cat > local-constraint/pkg_foo/dune <<EOF
  > (executable (name main) (modes byte))
  > EOF
  $ cat > local-constraint/pkg_foo/main.ml <<EOF
  > let () = print_endline "hello"
  > EOF
  $ (cd local-constraint && dune build pkg_foo/main.bc)
  File "dune-project", line 3, characters 0-58:
  3 | (package (name foo) (dir pkg_foo) (depends (bar (= 2.0))))
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The dependencies of local package "foo" could not be satisfied from
  the lockdir:
  Found version "1.0" of package "bar" which doesn't satisfy the required
  version constraint "= 2.0"
  Hint: The lockdir no longer contains a solution for the local packages in
  this project. Regenerate the lockdir by running: 'dune pkg lock'
  [1]

2. Unsatisfied external dependency with a hand-written lock directory:

  $ mkdir -p missing-dep/dune.lock missing-dep/pkg_foo
  $ cat > missing-dep/dune-project <<EOF
  > (lang dune 3.21)
  > (package (name foo) (dir pkg_foo) (depends missing_pkg))
  > EOF
  $ cat > missing-dep/dune.lock/lock.dune <<EOF
  > (lang package 0.1)
  > EOF
  $ cat > missing-dep/pkg_foo/dune <<EOF
  > (executable (name main) (modes byte))
  > EOF
  $ cat > missing-dep/pkg_foo/main.ml <<EOF
  > let () = print_endline "hello"
  > EOF
  $ (cd missing-dep && dune build pkg_foo/main.bc)
  File "dune-project", line 2, characters 0-56:
  2 | (package (name foo) (dir pkg_foo) (depends missing_pkg))
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The dependencies of local package "foo" could not be satisfied from
  the lockdir:
  Package "missing_pkg" is missing
  Hint: The lockdir no longer contains a solution for the local packages in
  this project. Regenerate the lockdir by running: 'dune pkg lock'
  [1]

3. Local package also present in the lock directory:

  $ mkdir -p duplicate-pkg/dune.lock duplicate-pkg/pkg_foo
  $ cat > duplicate-pkg/dune-project <<EOF
  > (lang dune 3.21)
  > (package (name foo) (dir pkg_foo))
  > EOF
  $ cat > duplicate-pkg/dune.lock/lock.dune <<EOF
  > (lang package 0.1)
  > EOF
  $ cat > duplicate-pkg/dune.lock/foo.pkg <<EOF
  > (version 1.0)
  > EOF
  $ cat > duplicate-pkg/pkg_foo/dune <<EOF
  > (executable (name main) (modes byte))
  > EOF
  $ cat > duplicate-pkg/pkg_foo/main.ml <<EOF
  > let () = print_endline "hello"
  > EOF
  $ (cd duplicate-pkg && dune build pkg_foo/main.bc)
  File "dune-project", line 2, characters 0-34:
  2 | (package (name foo) (dir pkg_foo))
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: A package named "foo" is defined locally but is also present in the
  lockdir
  Hint: The lockdir no longer contains a solution for the local packages in
  this project. Regenerate the lockdir by running: 'dune pkg lock'
  [1]
