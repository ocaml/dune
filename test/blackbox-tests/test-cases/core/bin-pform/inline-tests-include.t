%{bin:NAME} inside (include ...) in an inline_tests deps field
adds the .binaries dir to the test runner's PATH, matching the
behavior of a top-level %{bin:NAME} dep (see inline-tests.t).
Dep_conf_eval.unnamed mirrors named_paths_builder's include_envs
collection to drain the env contribution from Include_result.

  $ # Needed when upgrading this test to Dune language 3.25:
  $ # export DUNE_CONFIG__LANDLOCK=disabled
  $ make_mypkg_bin_project

  $ cat >deps.sexp <<'EOF'
  > (%{bin:mybin})
  > EOF

  $ write_bin_pform_inline_tests_fixture '(include deps.sexp)'

  $ dune runtest 2>&1

  $ env_added "$(cat path.out)" "$PATH" | censor
  $PWD/_build/.sandbox/$DIGEST1/_private/default/.binaries/$DIGEST2
