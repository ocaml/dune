This test demonstrates a local package that's in the same conflict-class of a
dependency.

  $ mkrepo
  $ add_mock_repo_if_needed

  $ mkpkg conflict-class

  $ mkpkg bar <<EOF
  > conflict-class: "ccc"
  > EOF

Local conflict class defined in a local package:

  $ cat >foo.opam <<EOF
  > opam-version: "2.0"
  > depends: [ "bar" ]
  > conflict-class: "ccc"
  > EOF

  $ cat >x.opam <<EOF
  > opam-version: "2.0"
  > depends: "foo"
  > EOF

  $ make_dune_project 3.11

  $ dune_pkg_lock_normalized
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  Couldn't solve the package dependency formula.
  Selected candidates: foo.dev x.dev
  - bar -> (problem)
      Rejected candidates:
        bar.0.0.1: In same conflict class (ccc) as foo
  [1]

Now the conflict class comes from the opam repository

  $ mkpkg foo <<EOF
  > depends: [ "bar" ]
  > conflict-class: "ccc"
  > EOF

  $ rm foo.opam

  $ dune_pkg_lock_normalized
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  Couldn't solve the package dependency formula.
  Selected candidates: foo.0.0.1 x.dev
  - bar -> (problem)
      Rejected candidates:
        bar.0.0.1: In same conflict class (ccc) as foo
  [1]

When foo belongs to two conflict classes, the order in which the solver
processes them affects which constraint explains the failure. Only dep.4
satisfies both constraints, but it is avoided and has a missing dependency.

  $ mkpkg foo <<EOF
  > conflict-class: ["a" "b"]
  > depends: [ "dep" {> "1"} "dep" {= "1" | = "4"} ]
  > EOF
  $ echo 'conflict-class: "b"' | mkpkg dep 1
  $ echo 'conflict-class: "a"' | mkpkg dep 2
  $ echo 'conflict-class: "a"' | mkpkg dep 3
  $ mkpkg dep 4 <<EOF
  > flags: [avoid-version]
  > depends: [ "missing" ]
  > EOF

The solver visits versions newest first and seals classes in reverse order
of their last addition. It therefore seals b before a, so the explanation
for dep.4 names dep.1 rather than dep.2 and dep.3.

  $ dune_pkg_lock_normalized
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  Couldn't solve the package dependency formula.
  Selected candidates: foo.0.0.1 x.dev
  - dep -> (problem)
      Rejected candidates:
        dep.4:
          Reason for rejection unknown:
          dep.1=false && dep.4=false && foo.0.0.1=true => (no solution
          found)=true
        dep.3: In same conflict class (a) as foo
        dep.2: In same conflict class (a) as foo
        dep.1: In same conflict class (b) as foo
  [1]
