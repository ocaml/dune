Test that dune can dynamically select a lockdir with a cond statement 

Disable portable lockdirs, as there's no need to generate platform-specific
lockdirs if each lockdir is portable across different platforms. The feature
for generating platform-specific lockdirs should be removed in favour of making
all lockdirs portable.
  $ export DUNE_CONFIG__PORTABLE_LOCK_DIR=disabled

  $ mkrepo

  $ mkpkg arm64-only <<EOF
  > install: [ "echo" "arm64-only" ]
  > EOF

  $ mkpkg linux-only <<EOF
  > install: [ "echo" "linux-only" ]
  > EOF

  $ mkpkg macos-only <<EOF
  > install: [ "echo" "macos-only" ]
  > EOF

  $ cat >dune-workspace <<EOF
  > (lang dune 3.13)
  > (lock_dir
  >  (path dune.macos.arm64.lock)
  >  (repositories mock)
  >  (solver_env
  >   (arch arm64)
  >   (os macos)))
  > (lock_dir
  >  (path dune.macos.lock)
  >  (repositories mock)
  >  (solver_env
  >   (arch amd64)
  >   (os macos)))
  > (lock_dir
  >  (path dune.linux.lock)
  >  (repositories mock)
  >  (solver_env
  >   (arch amd64)
  >   (os linux)))
  > (lock_dir
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (context
  >  (default
  >   (lock_dir (cond
  >    ((and
  >      (= %{architecture} arm64)
  >      (= %{system} macosx)) dune.macos.arm64.lock)
  >    ((= %{system} macosx) dune.macos.lock)
  >    ((= %{system} linux) dune.linux.lock)))))
  > EOF

  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (package
  >  (name foo)
  >  (depends
  >   (arm64-only (= :arch arm64))
  >   (macos-only (= :os macos))
  >   (linux-only (= :os linux))))
  > EOF

Generate all lockdirs:
  $ dune pkg lock dune.macos.arm64.lock
  Solution for dune.macos.arm64.lock:
  - arm64-only.0.0.1
  - macos-only.0.0.1
  $ dune pkg lock dune.macos.lock
  Solution for dune.macos.lock:
  - macos-only.0.0.1
  $ DUNE_TRACE=+sat dune pkg lock dune.linux.lock
  Solution for dune.linux.lock:
  - linux-only.0.0.1

The trace file is reset per dune invocation, so the assertion below
covers only the last pkg lock above (one SAT engine run, non-portable).

  $ dune trace cat \
  > | jq -s 'include "dune"; [ .[] | satSolveEvents ] | length'
  1

Demonstrate that the correct lockdir is being chosen by building packages that
are only dependent on on certain systems.

Build macos package on macos arm64:
  $ dune clean
  $ DUNE_CONFIG__OS=macos DUNE_CONFIG__ARCH=arm64 build_pkg macos-only
  macos-only

Build macos package on macos amd64:
  $ dune clean
  $ DUNE_CONFIG__OS=macos DUNE_CONFIG__ARCH=amd64 build_pkg macos-only
  macos-only

Build linux package on macos (will fail):
  $ dune clean
  $ DUNE_CONFIG__OS=macos DUNE_CONFIG__ARCH=amd64 build_pkg linux-only
  Error: Don't know how to build _build/_private/default/.pkg/linux-only/target
  [1]

Build macos package on linux (will fail):
  $ dune clean
  $ DUNE_CONFIG__OS=linux DUNE_CONFIG__ARCH=amd64 build_pkg macos-only
  Error: Don't know how to build _build/_private/default/.pkg/macos-only/target
  [1]

Build linux package on linux:
  $ dune clean
  $ DUNE_CONFIG__OS=linux DUNE_CONFIG__ARCH=amd64 build_pkg linux-only
  linux-only

Try setting the os to one which doesn't have a corresponding lockdir:
  $ dune clean
  $ DUNE_CONFIG__OS=windows build_pkg linux-only
  File "dune-workspace", lines 28-32, characters 3-172:
  28 |    ((and
  29 |      (= %{architecture} arm64)
  30 |      (= %{system} macosx)) dune.macos.arm64.lock)
  31 |    ((= %{system} macosx) dune.macos.lock)
  32 |    ((= %{system} linux) dune.linux.lock)))))
  Error: None of the conditions matched so no lockdir could be chosen.
  [1]

Explicitly declared and default locks do not need a matching context.

  $ DUNE_CONFIG__OS=windows dune pkg print-solver-env dune.linux.lock dune.lock 2>&1 | grep '^Solver environment for'
  Solver environment for lock directory dune.linux.lock:
  Solver environment for lock directory dune.lock:
  $ DUNE_CONFIG__OS=windows dune pkg print-solver-env 2>&1 | grep '^Solver environment for'
  Solver environment for lock directory dune.lock:

Test that cond statements can have a default value:
  $ cat >dune-workspace <<EOF
  > (lang dune 3.13)
  > (lock_dir
  >  (solver_env
  >   (arch amd64)
  >   (os linux))
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (context
  >  (default
  >   (lock_dir
  >    (cond
  >     (false non-existant)
  >     (default dune.lock)))))
  > EOF

  $ dune pkg lock dune.lock
  Solution for dune.lock:
  - linux-only.0.0.1
  $ dune clean
  $ build_pkg linux-only
  linux-only
