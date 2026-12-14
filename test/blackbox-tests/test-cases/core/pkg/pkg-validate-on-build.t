Test that we validate lockdirs before using them to build a package.

Disable portable lockdirs. This test exercise dune's ability to detect when
dune is asked to execute a build plan on a different platform than the platform
it was generated for. A similar case is possible with portable lockdirs where
the current platform isn't one of the platforms for which a solution exists in
the lockdir, and this is tested in "portable-lockdirs-custom-platforms".
  $ export DUNE_CONFIG__PORTABLE_LOCK_DIR=disabled

  $ mkrepo

  $ mkpkg a <<EOF
  > EOF

  $ mkpkg b <<EOF
  > EOF

  $ mkpkg bar <<EOF
  > depends: [
  >   "a" { ? custom }
  >   "b" { os = "macos" }
  > ]
  > EOF

Helper function that creates a workspace file with a given solver env.
  $ generate_workspace() {
  >  cat <<EOF
  > (lang dune 3.20)
  > (pkg enabled)
  > (lock_dir
  >  (repositories mock)
  > EOF
  >  cat
  >  cat <<EOF
  > )
  > (context
  >  (default
  >   (name default)))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > EOF
  > }

  $ generate_workspace > dune-workspace <<EOF
  > (solver_env
  >  (os macos))
  > EOF

  $ solve_project <<EOF
  > (lang dune 3.12)
  > (package
  >  (name foo)
  >  (depends bar))
  > EOF
  Solution for dune.lock:
  - b.0.0.1
  - bar.0.0.1

When the workspace and lockdir is consistent we can build packages in the lockdir.
  $ build_pkg bar

Now change the workspace so that the "os" solver variable is changed, but don't
regenerate the lockdir, leaving the project in an inconsistent state.
  $ generate_workspace > dune-workspace <<EOF
  > (solver_env
  >  (os linux))
  > EOF

Print an error when attempting to build when the lockdir and workspace disagree
about the value of a variable.
  $ build_pkg bar
  Error: The dependency solution relies on the assignment of the solver
  variable "os" to "macos" but the solver environment in the workspace would
  assign it the value "linux".
  Hint: This can happen if the "solver_env" or the "with-*" fields for the
  lockdir in the dune-workspace file have changed. Regenerate the lockdir by
  running:
  Hint: 'dune pkg lock'
  [1]

Also detect the case where a variable that was unassigned at solve time and
used during solving is later given a value in the workspace file:
  $ generate_workspace > dune-workspace <<EOF
  > (solver_env
  >  (os macos)
  >  (custom foo))
  > EOF

  $ build_pkg bar
  Error: The dependency solution relies on the variable "custom" not being
  assigned a value but the solver environment in the workspace would assign it
  the value "foo".
  Hint: This can happen if the "solver_env" or the "with-*" fields for the
  lockdir in the dune-workspace file have changed. Regenerate the lockdir by
  running:
  Hint: 'dune pkg lock'
  [1]

If we don't set a variable in the workspace but that variable appears in
lockdir metadata it's not an error because it might have got there by polling
the current system. Note that to prevent the "os" variable from being taken
from the current system it must be added to the unset variables in the
workspace.

  $ generate_workspace > dune-workspace <<EOF
  > (unset_solver_vars os)
  > EOF

Changing the qualifiers in the workspace without regenerating the lockdir is
also an error, since the lockdir records the qualifiers it was solved with.
  $ generate_qualifiers_workspace() {
  >  cat <<EOF
  > (lang dune 3.26)
  > (pkg enabled)
  > (lock_dir
  >  (repositories mock)
  >  (solver_env
  >   (os macos))
  >  (qualifiers $1))
  > (context
  >  (default
  >   (name default)))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > EOF
  > }

  $ generate_qualifiers_workspace "with-test with-doc" > dune-workspace
  $ dune pkg lock
  Solution for dune.lock:
  - b.0.0.1
  - bar.0.0.1
  $ build_pkg bar

  $ generate_qualifiers_workspace "with-test" > dune-workspace
  $ build_pkg bar
  Error: The lock dir is not in sync with your dune-workspace "with-doc"
  qualifier.
  Hint: Regenerate the lockdir by running 'dune pkg lock'
  [1]

  $ generate_qualifiers_workspace "with-dev-setup" > dune-workspace
  $ build_pkg bar
  Error: The lock dir is not in sync with your dune-workspace "with-test",
  "with-doc" and "with-dev-setup" qualifiers.
  Hint: Regenerate the lockdir by running 'dune pkg lock'
  [1]
