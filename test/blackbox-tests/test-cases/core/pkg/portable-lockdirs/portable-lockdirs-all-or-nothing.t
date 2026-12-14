Demonstrate that locking fails entirely when the requested platform set has no
joint solution: no partial lock directory is written.

  $ mkrepo
  $ add_mock_repo_if_needed

Make a package that is only available on macos.
  $ mkpkg foo <<EOF
  > available: os = "macos"
  > build: [
  >   ["mkdir" "-p" "%{lib}%/%{name}%"]
  >   ["touch" "%{lib}%/%{name}%/META"] # needed for dune to recognize this as a library
  > ]
  > EOF

  $ make_portable_lockdirs_project

The requested platforms include linux, where "foo" cannot be installed. The
failure is reported once for the requested platform set:

  $ write_linux_macos_workspace
  $ dune pkg lock
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  The dependency solver failed to find a solution for the requested platforms:
  - arch = x86_64; os = linux
  - arch = arm64; os = linux
  - arch = x86_64; os = macos
  - arch = arm64; os = macos
  ...with this error:
  Couldn't solve the package dependency formula.
  Selected candidates: foo.0.0.1 x.dev
  - foo -> (problem) on arch = arm64; os = linux
      No usable implementations:
        foo.0.0.1: Availability condition not satisfied
  - foo -> (problem) on arch = x86_64; os = linux
      No usable implementations:
        foo.0.0.1: Availability condition not satisfied
  [1]

No partial lock directory is written:

  $ test ! -e dune.lock

A macOS build should be able to autolock without a Linux solution (#17127).
Instead, autolocking fails because the package is not available on Linux.

  $ create_mock_repo
  $ enable_pkg
  $ DUNE_CONFIG__OS=macos dune build
  File "default/.lock/_unknown_", line 1, characters 0-0:
  Error: Couldn't solve the package dependency formula.
  Selected candidates: foo.0.0.1 x.dev
  - foo -> (problem) on arch = arm64; os = linux
      No usable implementations:
        foo.0.0.1: Availability condition not satisfied
  - foo -> (problem) on arch = x86_64; os = linux
      No usable implementations:
        foo.0.0.1: Availability condition not satisfied
  [1]

A package required on only one of several requested platforms must still name
that platform when it cannot be selected anywhere:

  $ write_linux_macos_workspace
  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends
  >   (foo
  >    (and
  >     (= :arch x86_64)
  >     (= :os linux)))))
  > EOF

  $ dune pkg lock
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  The dependency solver failed to find a solution for the requested platforms:
  - arch = x86_64; os = linux
  - arch = arm64; os = linux
  - arch = x86_64; os = macos
  - arch = arm64; os = macos
  ...with this error:
  Couldn't solve the package dependency formula.
  Selected candidates: x.dev
  - foo -> (problem) on arch = x86_64; os = linux
      No usable implementations:
        foo.0.0.1: Availability condition not satisfied
  [1]

Identical failures on two of four requested platforms must name both affected
platforms:

  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends
  >   (foo (= :os linux))))
  > EOF

  $ dune pkg lock
  Error:
  Unable to solve dependencies while generating lock directory: dune.lock
  
  The dependency solver failed to find a solution for the requested platforms:
  - arch = x86_64; os = linux
  - arch = arm64; os = linux
  - arch = x86_64; os = macos
  - arch = arm64; os = macos
  ...with this error:
  Couldn't solve the package dependency formula.
  Selected candidates: x.dev
  - foo -> (problem) on arch = arm64; os = linux
      No usable implementations:
        foo.0.0.1: Availability condition not satisfied
  - foo -> (problem) on arch = x86_64; os = linux
      No usable implementations:
        foo.0.0.1: Availability condition not satisfied
  [1]

When the platform set only contains platforms where the package is available,
locking succeeds:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.11)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock)
  >  (solve_for_platforms
  >   ((arch arm64)
  >    (os macos))))
  > EOF

  $ write_portable_lockdirs_project
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1
