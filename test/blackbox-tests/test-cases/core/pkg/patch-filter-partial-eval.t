Patch filters should be partially evaluated against the solver environment
(just like build/install command filters), dropping false filters (such as
{with-test}) and unwrapping true filters (such as {build}).

  $ mkrepo
  $ add_mock_repo_if_needed

  $ mkpkg p 1.0.0 <<'EOF'
  > patches: [
  >   "test.patch" { with-test }
  >   "always.patch" { build }
  > ]
  > build: [
  >   ["true"]
  > ]
  > EOF

  $ solve_project <<'EOF'
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends p))
  > EOF
  Solution for dune.lock:
  - p.1.0.0
  $ cat dune.lock/p.1.0.0.pkg
  (version 1.0.0)
  
  (build
   (all_platforms
    ((action
      (progn
       (when %{pkg-self:with-test} (patch test.patch))
       (when %{build} (patch always.patch))
       (run true))))))
