In portable lockdir mode, locking a package whose depexts reference a
platform-specific package (present on Linux, absent on macOS) must not crash
with a Code_error when merging platform branches.

  $ mkrepo
  $ add_mock_repo_if_needed

  $ mkpkg linux-only 1.0.0
  $ mkpkg a 1.0.0 <<'EOF'
  > depexts: [
  >   ["libfoo"] { linux-only:installed }
  > ]
  > EOF

  $ cat > dune-project <<'EOF'
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends
  >   a
  >   (linux-only (= :os linux))))
  > EOF

  $ DUNE_CONFIG__PORTABLE_LOCK_DIR=enabled dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - a.1.0.0
  
  Additionally, some packages will only be built on specific platforms.
  
  arch = arm64; os = linux
  arch = x86_64; os = linux:
  - linux-only.1.0.0
  $ cat dune.lock/a.1.0.0.pkg
  (version 1.0.0)
  
  (depexts
   ((libfoo) %{pkg:linux-only:installed}))
