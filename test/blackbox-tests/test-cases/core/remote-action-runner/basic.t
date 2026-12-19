Test whole-rule `--remote-action-runner` engine integration, CLI validation,
redirects, cacheability propagation, outcomes, tracing, and local fallbacks
using a self-contained mock remote action runner.

  $ make_dune_project 3.26
  $ RUNNER="$PWD/mock_runner.exe"

CLI validation: mutual exclusion fails before touching `_build/`.

  $ dune build --action-runner --remote-action-runner "$RUNNER"
  Error: --remote-action-runner cannot be combined with --action-runner or
  --sandbox-actions.
  [1]
  $ test ! -d _build

  $ dune build --sandbox-actions --remote-action-runner "$RUNNER"
  Error: --remote-action-runner cannot be combined with --action-runner or
  --sandbox-actions.
  [1]

Empty `DUNE_REMOTE_ACTION_RUNNER` is treated as unset.

  $ DUNE_REMOTE_ACTION_RUNNER="" dune build --action-runner

Command quoting/escaping and missing executable errors:

  $ dune build --remote-action-runner 'foo\'
  Error: Trailing backslash in remote action runner command "foo\\"
  [1]

  $ dune build --remote-action-runner '""'
  Error: Remote action runner executable must not be empty.
  [1]

  $ dune build --remote-action-runner nonexistent-remote-runner-xyz
  Error: Remote action runner executable "nonexistent-remote-runner-xyz" not
  found in PATH.
  [1]

Test remote rule execution: stdout/stderr/outputs redirects, `setenv`,
`chdir` + `progn` setup actions, accepted exit codes, `(deps (universe))`
cacheability, `stdout`-before-`stderr` ordering, numeric/boolean
`process_args` preservation, and local fallbacks.

  $ cat > dune <<'EOF'
  > (rule
  >  (target out.txt)
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "echo hello-remote"))))
  > 
  > (rule
  >  (target err.txt)
  >  (action
  >   (with-stderr-to %{target}
  >    (bash "echo hello-err >&2"))))
  > 
  > (rule
  >  (target both.txt)
  >  (action
  >   (with-outputs-to %{target}
  >    (setenv MY_VAR from-env
  >     (bash "echo $MY_VAR && echo both-err >&2")))))
  > 
  > (rule
  >  (target setup_out.txt)
  >  (action
  >   (no-infer
  >    (chdir sub
  >     (progn
  >      (write-file in.txt "written-in-sub")
  >      (with-stdout-to %{target}
  >       (bash "cat in.txt")))))))
  > 
  > (rule
  >  (target universe.txt)
  >  (deps (universe))
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "echo universe-run"))))
  > 
  > (rule
  >  (target accepted.txt)
  >  (action
  >   (with-accepted-exit-codes 42
  >    (with-stdout-to %{target}
  >     (bash "echo ok-42 && exit 42")))))
  > 
  > (rule
  >  (target ordered.txt)
  >  (action
  >   (bash "echo from-stdout && echo from-stderr >&2 && echo done > ordered.txt")))
  > 
  > (rule
  >  (target args.txt)
  >  (action
  >   (with-stdout-to %{target}
  >    (run echo 42 true 0.5))))
  > 
  > (rule
  >  (target local_copy.txt)
  >  (action (copy out.txt %{target})))
  > 
  > (rule
  >  (target fail.txt)
  >  (action (bash "echo boom >&2 && exit 7")))
  > EOF

  $ DUNE_REMOTE_ACTION_RUNNER="$RUNNER" dune build ./out.txt ./err.txt ./both.txt ./setup_out.txt ./universe.txt ./accepted.txt ./ordered.txt ./args.txt ./local_copy.txt
  from-stdout
  from-stderr
  $ cat _build/default/out.txt
  hello-remote
  $ cat _build/default/err.txt
  hello-err
  $ cat _build/default/both.txt
  from-env
  both-err
  $ cat _build/default/setup_out.txt
  written-in-sub
  $ cat _build/default/universe.txt
  universe-run
  $ cat _build/default/accepted.txt
  ok-42
  $ cat _build/default/args.txt
  42 true 0.5
  $ cat _build/default/local_copy.txt
  hello-remote

Verify `remote-rule` trace events and that remote rules do not materialize host sandboxes:
- `do_not_cache` / `skip_cache_lookup` are `true` for `(deps (universe))` and `false` for normal rules
- reserved keys like `prog` in runner `trace_args` are filtered out
- `process_args` preserves `"42"`, `"true"`, `"0.5"` as strings (not JSON numbers/booleans)
- `local_copy.txt` ran locally (8 remote rules, not 9) and is the only rule that created a host sandbox (1 sandbox `create` event under the test suite's `DUNE_SANDBOX`)

  $ dune trace cat | jq -s '
  >   [ .[] | select(.name == "remote-rule") ] as $r
  >   | { count: ($r | length)
  >     , sandbox_creates: ([ .[] | select(.cat == "sandbox" and .name == "create") ] | length)
  >     , universe_no_cache: ($r | any(.args.do_not_cache == true and .args.skip_cache_lookup == true))
  >     , normal_cacheable: ($r | any(.args.do_not_cache == false and .args.skip_cache_lookup == false))
  >     , reserved_prog_filtered: ($r | all(.args.prog != "should-be-filtered"))
  >     , string_args: ([ $r[] | select(.args.process_args == ["42", "true", "0.5"]) ] | length)
  >     }
  > '
  {
    "count": 8,
    "sandbox_creates": 1,
    "universe_no_cache": true,
    "normal_cacheable": true,
    "reserved_prog_filtered": true,
    "string_args": 1
  }

Non-zero exit code reports cleanly:

  $ dune build --remote-action-runner "$RUNNER" ./fail.txt 2>&1 | sed 's|Command: .*|Command: <CMD>|'
  File "dune", lines 59-61, characters 0-68:
  59 | (rule
  60 |  (target fail.txt)
  61 |  (action (bash "echo boom >&2 && exit 7")))
  Error: Command exited with code 7.
  Command: <CMD>
  boom
  [1]

Embedded `File ...` compiler error omits the outer dune stanza and command wrapper:

  $ rm -rf _build
  $ dune build --remote-action-runner "$RUNNER --mode embedded-error" ./out.txt
  File "bad.ml", line 1, characters 0-3:
  1 | bad
  Error: Unbound value bad
  [1]

Runner `Timed_out` and `Failed` outcomes report cleanly without sentinel `exit_code`:

  $ rm -rf _build
  $ dune build --remote-action-runner "$RUNNER --mode timeout" ./out.txt
  File "dune", lines 1-5, characters 0-93:
  1 | (rule
  2 |  (target out.txt)
  3 |  (action
  4 |   (with-stdout-to %{target}
  5 |    (bash "echo hello-remote"))))
  Error: Remote action timed out.
  partial-out
  partial-err
  [1]
  $ dune trace cat | jq -s '[ .[] | select(.name == "remote-rule") | { outcome: .args.outcome, has_exit_code: (.args | has("exit_code")) } ]'
  [
    {
      "outcome": "timed_out",
      "has_exit_code": false
    }
  ]

  $ rm -rf _build
  $ dune build --remote-action-runner "$RUNNER --mode fail" ./out.txt
  File "dune", lines 1-5, characters 0-93:
  1 | (rule
  2 |  (target out.txt)
  3 |  (action
  4 |   (with-stdout-to %{target}
  5 |    (bash "echo hello-remote"))))
  Error: Remote action runner failed to execute action.
  simulated runner failure
  [1]
  $ dune trace cat | jq -s '[ .[] | select(.name == "remote-rule") | { outcome: .args.outcome, has_exit_code: (.args | has("exit_code")) } ]'
  [
    {
      "outcome": "failed",
      "has_exit_code": false
    }
  ]
