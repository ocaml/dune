Basic usage of portable lockdirs.

  $ mkrepo
  $ add_mock_repo_if_needed

Create a package that writes a different value to some files depending on the os and arch.
  $ mkpkg foo <<EOF
  > build: [
  >   ["mkdir" "-p" share "%{lib}%/%{name}%"]
  >   ["touch" "%{lib}%/%{name}%/META"] # needed for dune to recognize this as a library
  >   ["sh" "-c" "echo Darwin > %{share}%/kernel"] { os = "macos" }
  >   ["sh" "-c" "echo Linux > %{share}%/kernel"] { os = "linux" }
  >   ["sh" "-c" "echo x86_64 > %{share}%/machine"] { arch = "x86_64" }
  >   ["sh" "-c" "echo arm64 > %{share}%/machine"] { arch = "arm64" }
  > ]
  > EOF

  $ make_portable_lockdirs_project

By default the lock directory targets just the current OS and architecture.

  $ DUNE_CONFIG__OS=macos DUNE_CONFIG__ARCH=arm64 dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1
  $ test -f dune.lock/foo.0.0.1.pkg
  $ sed -n '/^(solved_for_platforms/,$p' dune.lock/lock.dune
  (solved_for_platforms
   ((arch arm64)
    (os macos)))

Relocking on a different host warns and shows how to support both.

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1
  Warning: Default platform for dune.lock changed to arch = x86_64; os = linux.
  Hint: To keep all platforms, add this to lock_dir in dune-workspace:
  Hint:
  (solve_for_platforms ((arch x86_64) (os linux)) ((arch arm64) (os macos)))
  Hint: Then rerun 'dune pkg lock'.

Changing only the distribution should not trigger a warning.

  $ DUNE_CONFIG__OS_DISTRIBUTION=fedora dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1

Request both systems and architectures explicitly.

  $ write_linux_macos_workspace
  $ DUNE_TRACE=+sat dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1

The SAT engine runs once across all requested platforms.

  $ dune trace cat \
  > | jq -s 'include "dune"; [ .[] | satSolveEvents ] | length'
  1

  $ cat ${default_lock_dir}/lock.dune
  (lang package 0.1)
  
  (dependency_hash 36e640fbcda71963e7e2f689f6c96c3e)
  
  (repositories
   (complete false)
   (used))
  
  (solved_for_platforms
   ((arch x86_64)
    (os linux))
   ((arch arm64)
    (os linux))
   ((arch x86_64)
    (os macos))
   ((arch arm64)
    (os macos)))

  $ cat ${default_lock_dir}/foo.0.0.1.pkg
  (version 0.0.1)
  
  (build
   (choice
    ((((arch x86_64) (os linux)))
     ((action
       (progn
        (run mkdir -p %{share} %{lib}/%{pkg-self:name})
        (run touch %{lib}/%{pkg-self:name}/META)
        (run sh -c "echo Linux > %{share}/kernel")
        (run sh -c "echo x86_64 > %{share}/machine")))))
    ((((arch arm64) (os linux)))
     ((action
       (progn
        (run mkdir -p %{share} %{lib}/%{pkg-self:name})
        (run touch %{lib}/%{pkg-self:name}/META)
        (run sh -c "echo Linux > %{share}/kernel")
        (run sh -c "echo arm64 > %{share}/machine")))))
    ((((arch x86_64) (os macos)))
     ((action
       (progn
        (run mkdir -p %{share} %{lib}/%{pkg-self:name})
        (run touch %{lib}/%{pkg-self:name}/META)
        (run sh -c "echo Darwin > %{share}/kernel")
        (run sh -c "echo x86_64 > %{share}/machine")))))
    ((((arch arm64) (os macos)))
     ((action
       (progn
        (run mkdir -p %{share} %{lib}/%{pkg-self:name})
        (run touch %{lib}/%{pkg-self:name}/META)
        (run sh -c "echo Darwin > %{share}/kernel")
        (run sh -c "echo arm64 > %{share}/machine")))))))

  $ DUNE_CONFIG__ARCH=arm64 dune build
  $ cat $pkg_root/foo/target/share/kernel
  Linux
  $ cat $pkg_root/foo/target/share/machine
  arm64

  $ DUNE_CONFIG__OS=macos DUNE_CONFIG__ARCH=x86_64 DUNE_CONFIG__OS_FAMILY=homebrew DUNE_CONFIG__OS_DISTRIBUTION=homebrew DUNE_CONFIG__OS_VERSION=15.3.1 dune build
  $ cat $pkg_root/foo/target/share/kernel
  Darwin
  $ cat $pkg_root/foo/target/share/machine
  x86_64

Relocking a named directory with the old four-platform default should suggest
all four platforms exactly once and name the affected directory.

  $ mv dune.lock ci.lock
  $ write_portable_lockdir_workspace <<'EOF'
  > (lock_dir (path ci.lock) (repositories mock))
  > EOF
  $ dune pkg lock ci.lock
  Solution for ci.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1
  Warning: Default platform for ci.lock changed to arch = x86_64; os = linux.
  Hint: To keep all platforms, add this to lock_dir in dune-workspace:
  Hint:
  (solve_for_platforms
   ((arch x86_64) (os linux))
   ((arch arm64) (os linux))
   ((arch x86_64) (os macos))
   ((arch arm64) (os macos)))
  Hint: Then rerun 'dune pkg lock ci.lock'.
  $ sed -n '/^(solved_for_platforms/,$p' ci.lock/lock.dune
  (solved_for_platforms
   ((arch x86_64)
    (os linux)))

An empty OS override must not be used as the default platform.

  $ DUNE_CONFIG__OS= dune pkg lock ci.lock
  Error: Could not determine the current operating system and architecture.
  Hint: Unset DUNE_CONFIG__OS or give it a non-empty value.
  [1]
