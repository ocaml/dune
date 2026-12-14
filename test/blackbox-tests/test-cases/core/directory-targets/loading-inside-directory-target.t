This test tries to load the rules in a directory that is a target of another
rule.

  $ make_directory_targets_project 3.4

  $ cat >dune <<EOF
  > (rule
  >  (deps (sandbox always))
  >  (targets (dir output))
  >  (action (bash "echo creating output dir && mkdir -p output/a && touch output/a/b")))
  > EOF

  $ loadedDirs() {
  > jq -c 'select(.name == "load-dir") | .args'
  > }

  $ build() {
  > dune build $@
  > dune trace cat | loadedDirs
  > }

  $ export DUNE_TRACE=debug

  $ build output/
  creating output dir
  {"dir":"_build/default"}
  {"dir":"_build/default/.dune"}
  $ find _build/default/output
  _build/default/output
  _build/default/output/a
  _build/default/output/a/b

We are loading the rules in output/a and while making sure that we don't delete
and re-create output/b. The following should not re-run the rule that recreates
output/

  $ build output/a/b
  {"dir":"_build/default/output/a"}
  {"dir":"_build/default"}
  {"dir":"_build/default/.dune"}
  $ find _build/default/output
  _build/default/output
  _build/default/output/a
  _build/default/output/a/b

Now we try loading the rules in output/a and make sure that nothing is deleted:

  $ dune rules --root . --format=json output/a/ | jq .
  [
    {
      "deps": [],
      "targets": {
        "files": [],
        "directories": [
          "_build/default/output"
        ]
      },
      "context": "default",
      "action": [
        "chdir",
        "_build/default",
        [
          "bash",
          "echo creating output dir && mkdir -p output/a && touch output/a/b"
        ]
      ]
    }
  ]

  $ dune trace cat | loadedDirs
  {"dir":"_build/default/output"}
  {"dir":"_build/default"}
  {"dir":"_build/default/.dune"}

  $ find _build/default/output
  _build/default/output
  _build/default/output/a
  _build/default/output/a/b

Once a promoted directory target already exists in the source tree, inspecting
rules, targets, or aliases inside it must still treat it as a directory target
rather than a source directory.

  $ mkdir promoted-inspect; cd promoted-inspect
  $ make_directory_targets_project 3.4
  $ cat >dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (deps (sandbox always))
  >  (targets (dir promoted))
  >  (action (bash "mkdir -p promoted/a && echo ok > promoted/a/b")))
  > EOF
  $ dune build promoted
  $ dune rules --root . --format=json promoted/a/ | jq .
  [
    {
      "deps": [],
      "targets": {
        "files": [],
        "directories": [
          "_build/default/promoted"
        ]
      },
      "context": "default",
      "action": [
        "chdir",
        "_build/default",
        [
          "bash",
          "mkdir -p promoted/a && echo ok > promoted/a/b"
        ]
      ]
    }
  ]
  $ test -f _build/default/promoted/a/b
  $ dune describe targets promoted 2>&1
  Error: Directory promoted is a directory target. This command does not
  support the inspection of directory targets.
  [1]
  $ dune build @@promoted/default 2>&1
  Error: No rule found for alias promoted/default
  [1]
