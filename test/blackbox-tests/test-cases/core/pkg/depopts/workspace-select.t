Demonstrate how depopts can be forced in the workspace

  $ mkrepo

  $ mkpkg foo
  $ mkpkg bar
  $ mkpkg baz

  $ solve_project <<EOF
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depopts foo bar))
  > EOF
  Solution for dune.lock:
  (no dependencies to lock)

Select just foo

  $ cat >dune-workspace <<EOF
  > (lang dune 3.10)
  > (lock_dir
  >  (depopts foo)
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - foo.0.0.1
  $ cp dune-workspace foo.workspace

Select both foo and bar

  $ cat >dune-workspace <<EOF
  > (lang dune 3.10)
  > (lock_dir
  >  (depopts foo bar)
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - bar.0.0.1
  - foo.0.0.1

Select a package that is not listed as depopt

  $ cat >dune-workspace <<EOF
  > (lang dune 3.10)
  > (lock_dir
  >  (depopts baz)
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  (no dependencies to lock)


Select garbage

  $ cat >dune-workspace <<EOF
  > (lang dune 3.10)
  > (lock_dir
  >  (depopts z)
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > EOF

  $ dune_pkg_lock_normalized
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  Couldn't solve the package dependency formula.
  The following packages couldn't be found: z
  [1]

Select a depopt whose version constraint the locked version does not satisfy.
Only the depopt's filter decides whether it is kept, so foo is still locked:

  $ mv foo.workspace dune-workspace
  $ solve_project <<EOF
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depopts (foo (>= 2))))
  > EOF
  Solution for dune.lock:
  - foo.0.0.1

Unlike a version condition on a project's depopt, a lock directory constraint
should restrict the version selected by the solver.

  $ mkpkg foo 2
  $ make_dune_project 3.26
  $ echo '(package (name app) (depopts foo))' >> dune-project
  $ workspace() {
  >   cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (repository (name mock) (url "$(default_repo_path)"))
  > (lock_dir (repositories mock) $1)
  > EOF
  > }

A constraint alone does not select foo:

  $ workspace '(constraints (foo (= 0.0.1)))'
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  (no dependencies to lock)

Selecting foo applies the constraint, even when no version satisfies it:

  $ workspace '(depopts foo) (constraints (foo (= 0.0.1)))'
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - foo.0.0.1
  $ workspace '(depopts foo) (constraints (foo (= 3)))'
  $ dune_pkg_lock_normalized
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  Couldn't solve the package dependency formula.
  Selected candidates: app.dev app&foo
  - foo -> (problem)
      Lock directory requires = 3
      Rejected candidates:
        foo.2: Incompatible with restriction: = 3
        foo.0.0.1: Incompatible with restriction: = 3
  [1]

An inactive constraint must not prevent selection:

  $ workspace '(depopts foo) (constraints (foo (and (= :os never) (= 0.0.1))))'
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - foo.2

The same constraint should select the older version only on Linux:

  $ platform() {
  >   workspace "(solve_for_platforms ((os $1) (arch x86_64)))
  >              (depopts foo) (constraints (foo (and (= :os linux) (= 0.0.1))))"
  >   dune_pkg_lock_normalized
  > }
  $ platform macos
  Solution for dune.lock:
  - foo.2
  $ platform linux
  Solution for dune.lock:
  - foo.0.0.1

Remove the local package and solve for one platform so that foo is the only
solver root. No local package needs foo, so it is dropped from the lockdir
after solving. The impossible constraint should still prevent a solution:

  $ make_dune_project 3.26
  $ workspace '(solve_for_platforms ((os linux) (arch x86_64)))
  >            (depopts foo) (constraints (foo (= 3)))'
  $ dune_pkg_lock_normalized
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  Couldn't solve the package dependency formula.
  Selected candidates: foo
  - foo -> (problem)
      Lock directory requires = 3
      Rejected candidates:
        foo.2: Incompatible with restriction: = 3
        foo.0.0.1: Incompatible with restriction: = 3
  [1]
