%{bin:NAME} deps under sandboxing.

Dune's sandbox relocates the .binaries directory in PATH into the sandbox so
resolved binaries point inside the sandbox root.

  $ make_mypkg_bin_project

  $ cat >dune <<'EOF'
  > (rule
  >  (deps (sandbox always) %{bin:mybin})
  >  (action
  >   (with-stdout-to out
  >    (bash "pwd; command -v mybin; mybin"))))
  > EOF

The action runs in the sandbox; both pwd and the resolved mybin path point
inside the sandbox:

  $ dune build out --sandbox symlink 2>&1
  $ cat _build/default/out | censor
  $PWD/_build/.sandbox/$DIGEST1/default
  $PWD/_build/.sandbox/$DIGEST1/_private/default/.binaries/$DIGEST2/mybin
  hello from mybin

The rule's deps include the build artifact and the .binaries
symlink. Both are paths under the un-sandboxed _build/:

  $ dune rules --format=json _build/default/out \
  >   | jq_dune '.[] | ruleDepFilePaths' \
  >   | grep mybin | censor
  "_build/_private/default/.binaries/$DIGEST/mybin"
  "_build/default/src/mybin.bc"
