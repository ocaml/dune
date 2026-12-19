Test locking a package whose opam `files/` directory contains a read-only file.

  $ mkrepo
  $ mkpkg foo <<'EOF'
  > EOF
  $ mkdir -p "$mock_packages/foo/foo.0.0.1/files"
  $ echo hello > "$mock_packages/foo/foo.0.0.1/files/readonly.txt"
  $ chmod 444 "$mock_packages/foo/foo.0.0.1/files/readonly.txt"
  $ add_mock_repo_if_needed

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name app) (depends foo))
  > EOF

  $ dune pkg lock 2>&1 | sed 's|dune_[0-9a-f]*_lock|<tmp_lock>|g'
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1
  Error: open(<tmp_lock>/foo.0.0.1.files/readonly.txt): Permission denied
  [1]
  $ cat dune.lock/foo.0.0.1.files/readonly.txt
  cat: dune.lock/foo.0.0.1.files/readonly.txt: No such file or directory
  [1]
