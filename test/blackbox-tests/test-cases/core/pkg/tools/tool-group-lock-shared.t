An inheriting tool group reuses the packages of its context where it can.
Packages it must lock itself are those whose version, or whose dependency
closure, differs from the context's.

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg bar 0.0.2 <<EOF
  > EOF
  $ mkpkg qax <<EOF
  > depends: [ "bar" ]
  > EOF
  $ mkpkg qux <<EOF
  > depends: [ "bar" {= "0.0.2"} ]
  > EOF
  $ mkpkg quux <<EOF
  > depends: [ "qax" ]
  > EOF

The project locks bar.0.0.1 and qax on top of it:

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends (bar (= 0.0.1)) qax))
  > EOF
  $ workspace () {
  >   cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > $1
  > EOF
  > }
  $ workspace ""
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1
  - qax.0.0.1


A tool whose dependency closure is identical to the context's locks only
itself. qax and bar are reused, even though bar.0.0.2 is available:

  $ workspace "(tool_group
  >  (tools quux)
  >  (inherit (context default)))"
  $ dune tools install quux
  Solution for _build/.dev-tools.locks/quux:
  - bar.0.0.1
  - qax.0.0.1
  - quux.0.0.1

  $ ls _build/.dev-tools.locks/quux
  bar.pkg
  lock.dune
  qax.pkg
  quux.pkg

A tool that needs a different version of a shared package gets its own
copy, since nothing requires the context's version:

  $ workspace "(tool_group
  >  (tools qux)
  >  (inherit (context default)))"
  $ dune tools install qux
  Solution for _build/.dev-tools.locks/qux:
  - bar.0.0.2
  - qux.0.0.1

  $ ls _build/.dev-tools.locks/qux
  bar.pkg
  lock.dune
  qux.pkg

A package that keeps the context's version but depends on a package the
group changed is not shared either. The group locks and builds it itself:

  $ workspace "(tool_group
  >  (name mixed)
  >  (tools qux qax)
  >  (inherit (context default)))"
  $ dune tools install mixed
  Solution for _build/.dev-tools.locks/mixed:
  - bar.0.0.2
  - qax.0.0.1
  - qux.0.0.1

  $ ls _build/.dev-tools.locks/mixed
  bar.pkg
  lock.dune
  qax.pkg
  qux.pkg

Listing a package in shared_packages makes reuse a requirement: the solve
fails rather than lock a different version:

  $ workspace "(tool_group
  >  (tools qux)
  >  (inherit (context default) (shared_packages bar)))"
  $ dune tools install qux
  Error: Unable to solve dependencies for the following lock directories:
  Lock directory _build/.dev-tools.locks/qux:
  Couldn't solve the package dependency formula.
  Selected candidates: bar.0.0.1 qux_tool_group.dev
  - qux -> (problem)
      Rejected candidates:
        qux.0.0.1: Requires bar = 0.0.2
  [1]


A package named in shared_packages must be in the context's lock dir:

  $ workspace "(tool_group
  >  (tools quux)
  >  (inherit (context default) (shared_packages nosuch)))"
  $ dune tools install quux
  File "dune-workspace", lines 9-11, characters 0-80:
   9 | (tool_group
  10 |  (tools quux)
  11 |  (inherit (context default) (shared_packages nosuch)))
  Error: The following shared packages are not in the lock directory of context
  "default": nosuch
  [1]

A conflict declared by a shared package should still be enforced. rival
conflicts with needs-rival, which depends on it:

  $ mkpkg rival <<EOF
  > conflicts: [ "needs-rival" ]
  > EOF
  $ mkpkg needs-rival <<EOF
  > depends: [ "rival" ]
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends rival))
  > EOF
  $ workspace "(tool_group
  >  (tools needs-rival)
  >  (inherit (context default) (shared_packages rival)))"
  $ dune pkg lock > /dev/null 2>&1
  $ dune tools install needs-rival
  Error: Unable to solve dependencies for the following lock directories:
  Lock directory _build/.dev-tools.locks/needs-rival:
  Couldn't solve the package dependency formula.
  Selected candidates: needs-rival_tool_group.dev rival.0.0.1
  - needs-rival -> (problem)
      rival 0.0.1 requires conflict with all versions
      Rejected candidates:
        needs-rival.0.0.1:
          Incompatible with restriction: conflict with all versions
  [1]

A shared package can have an optional dependency that only the group selects.
opt optionally depends on extra. The project does not use extra, but
needs-both depends on both:

  $ mkpkg opt <<EOF
  > depopts: [ "extra" ]
  > EOF
  $ mkpkg extra <<EOF
  > EOF
  $ mkpkg needs-both <<EOF
  > depends: [ "opt" "extra" ]
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends opt))
  > EOF
  $ workspace "(tool_group
  >  (tools needs-both)
  >  (inherit (context default) (shared_packages opt)))"
  $ dune pkg lock > /dev/null 2>&1

In the group, opt would be built with extra, so it cannot be the context's
opt, and installing the group fails. Known limitation: the error is only found
after the lock directory has been written, so the lock directory is left
behind.

  $ dune tools install needs-both
  Solution for _build/.dev-tools.locks/needs-both:
  - extra.0.0.1
  - needs-both.0.0.1
  - opt.0.0.1
  File "dune-workspace", lines 9-11, characters 0-83:
   9 | (tool_group
  10 |  (tools needs-both)
  11 |  (inherit (context default) (shared_packages opt)))
  Error: Cannot reuse the required build of opt
  [1]
  $ ls _build/.dev-tools.locks/needs-both
  extra.pkg
  lock.dune
  needs-both.pkg
  opt.pkg
