A regular dependency selected from a disjunction alongside a {post} branch
must not be dropped from the lockfile's depends list.

  $ mkrepo
  $ add_mock_repo_if_needed

  $ mkpkg b 1.0.0
  $ mkpkg c 1.0.0
  $ mkpkg p 1.0.0 <<'EOF'
  > depends: [ ("a" {post} & "b") | "c" ]
  > EOF

  $ solve_project <<'EOF'
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends p b))
  > EOF
  Solution for dune.lock:
  - b.1.0.0
  - c.1.0.0
  - p.1.0.0
  $ cat dune.lock/p.1.0.0.pkg
  (version 1.0.0)
  
  (depends
   (all_platforms (c)))
