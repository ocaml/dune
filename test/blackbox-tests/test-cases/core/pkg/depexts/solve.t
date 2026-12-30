Solving would add opam 'depext' field to lock directory packages

  $ mkrepo
  $ add_mock_repo_if_needed

Make a package for the library with depexts:
  $ mkpkg foo <<EOF
  > depexts: [["unzip" "gnupg"]]
  > EOF

Make a project that uses the foo library:
  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (package
  >  (name bar)
  >  (depends foo))
  > EOF

locking would add the opam 'depext' field to foo.pkg
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - foo.0.0.1
  $ cat ${default_lock_dir}/foo.0.0.1.pkg
  (version 0.0.1)
  
  (depexts
   (unzip gnupg))

An empty depexts list should be accepted without spurious entries:
  $ mkpkg empty-depext <<EOF
  > depexts: []
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (package
  >  (name bar)
  >  (depends empty-depext))
  > EOF
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - empty-depext.0.0.1
  $ cat ${default_lock_dir}/empty-depext.0.0.1.pkg
  (version 0.0.1)

Omitting only the outer list brackets in depexts is accepted (matching opam):
  $ mkpkg outer-unbracketed-depext <<EOF
  > depexts: ["git"] {os = "linux"}
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (package
  >  (name bar)
  >  (depends outer-unbracketed-depext))
  > EOF
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - outer-unbracketed-depext.0.0.1
  $ cat ${default_lock_dir}/outer-unbracketed-depext.0.0.1.pkg
  (version 0.0.1)
  
  (depexts
   ((git)
    (= %{os} linux)))

Unbracketed inner package names in depexts are rejected (matching opam):
  $ mkpkg single-depext <<EOF
  > depexts: [ "git" {os = "linux"} ]
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (package
  >  (name bar)
  >  (depends single-depext))
  > EOF
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - single-depext.0.0.1
  $ cat ${default_lock_dir}/single-depext.0.0.1.pkg
  (version 0.0.1)
