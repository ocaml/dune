On Windows, opam packages use os-distribution to choose between Cygwin and MSYS2,
and os-family to recognise Windows.

  $ mkrepo
  $ mkpkg unix-shims
  $ mkpkg windows-shims
  $ mkpkg compiler <<'EOF'
  > depends: [
  >   "unix-shims" {os = "win32" &
  >     (os-distribution = "cygwin" | os-distribution = "msys2")}
  >   "windows-shims" {os-family = "windows"}
  > ]
  > build: [
  >   ["echo" "unix-shims: %{unix-shims:installed}%"]
  >   ["echo" "windows-shims: %{windows-shims:installed}%"]
  > ]
  > EOF
  $ add_mock_repo_if_needed
  $ enable_pkg
  $ cat > dune-project <<'EOF'
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends compiler))
  > EOF

On Windows, use the platform that Dune detects. Simulate Cygwin elsewhere.

  $ if [ "${OS:-}" = Windows_NT ]; then
  >   unset DUNE_CONFIG__OS DUNE_CONFIG__OS_DISTRIBUTION DUNE_CONFIG__OS_FAMILY
  > else
  >   export DUNE_CONFIG__OS=win32
  >   export DUNE_CONFIG__OS_DISTRIBUTION=cygwin
  >   export DUNE_CONFIG__OS_FAMILY=windows
  > fi

CR: Automatic locking only uses the architecture and the OS of the host, so it
leaves out both dependencies.

  $ dune build @pkg-install
  unix-shims: false
  windows-shims: false

Naming the whole platform includes them.

  $ write_portable_lockdir_workspace <<'EOF'
  > (lock_dir
  >  (repositories mock)
  >  (solve_for_platforms
  >   ((arch x86_64)
  >    (os win32)
  >    (os-distribution cygwin)
  >    (os-family windows))))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - compiler.0.0.1
  - unix-shims.0.0.1
  - windows-shims.0.0.1

CR: The hint for a missing platform leaves them out too.

  $ write_portable_lockdir_workspace <<'EOF'
  > (lock_dir
  >  (repositories mock)
  >  (solve_for_platforms ((os linux))))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - compiler.0.0.1
  $ dune build @pkg-install > output 2>&1
  [1]
  $ grep Hint output || cat output
  Hint: Try adding the following to dune-workspace:
  Hint: (lock_dir (solve_for_platforms ((arch x86_64) (os win32))))
  Hint: ...and then rerun 'dune pkg lock'
