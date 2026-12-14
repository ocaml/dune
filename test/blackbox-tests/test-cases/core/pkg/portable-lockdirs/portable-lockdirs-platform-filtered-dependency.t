Validating a portable lockdir whose local package has a dependency filtered by
platform.

  $ mkrepo
  $ write_linux_macos_workspace

  $ mkpkg linux-tool

A local package that depends on linux-tool only on linux:
  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends (linux-tool (= :os linux))))
  > EOF

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  (none)
  
  Additionally, some packages will only be built on specific platforms.
  
  arch = arm64; os = linux
  arch = x86_64; os = linux:
  - linux-tool.0.0.1

The lockdir contains linux-tool, enabled on the linux platforms only:
  $ cat ${source_lock_dir}/linux-tool.0.0.1.pkg
  (version 0.0.1)
  
  (enabled_on_platforms
   (only
    ((arch x86_64)
     (os linux))
    ((arch arm64)
     (os linux))))

On linux, linux-tool is a dependency of the local package x, so the lockdir
should be accepted by both of the following commands. The output below records
the current, incorrect behaviour: the dependency filter is evaluated without
the platform variables, so linux-tool is reported as unreachable.
  $ DUNE_CONFIG__OS=linux DUNE_CONFIG__ARCH=x86_64 dune pkg validate-lockdir
  Lockdir dune.lock does not contain a solution for local packages:
  Error: The lockdir contains packages which are not among the transitive
  dependencies of any local package:
  - linux-tool.0.0.1
  Hint: The lockdir no longer contains a solution for the local packages in
  this project. Regenerate the lockdir by running: 'dune pkg lock'
  Error: Some lockdirs do not contain solutions for local packages:
  - dune.lock
  [1]

  $ DUNE_CONFIG__OS=linux DUNE_CONFIG__ARCH=x86_64 dune describe pkg list-locked-dependencies
  Error: The lockdir contains packages which are not among the transitive
  dependencies of any local package:
  - linux-tool.0.0.1
  Hint: The lockdir no longer contains a solution for the local packages in
  this project. Regenerate the lockdir by running: 'dune pkg lock'
  [1]
