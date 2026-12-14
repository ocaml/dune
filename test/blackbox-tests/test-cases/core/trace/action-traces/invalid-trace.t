Invalid traces should be an error

  $ make_dune_project 3.22

  $ cat >dune <<'EOF'
  > (rule
  >  (alias foo)
  >  (action (bash "mkdir $DUNE_ACTION_TRACE_DIR && echo foo > $DUNE_ACTION_TRACE_DIR/trace.csexp")))
  > EOF

  $ dune build @foo 2>&1 | dune_cmd subst '_build/.*' '_build/REDACTED'
  File "dune", lines 1-3, characters 0-116:
  1 | (rule
  2 |  (alias foo)
  3 |  (action (bash "mkdir $DUNE_ACTION_TRACE_DIR && echo foo > $DUNE_ACTION_TRACE_DIR/trace.csexp")))
  Error: invalid action trace in
  _build/REDACTED
  [1]

A failed action still collects its trace event.

  $ cat >dune <<'EOF'
  > (rule
  >  (alias failed)
  >  (action
  >   (bash "action_trace -name failed -cat bar -arg baz; exit 1")))
  > EOF

  $ dune build @failed >/dev/null 2>&1 ||
  >   dune trace cat --only-actions |
  >   jq_dune -s '
  >     redactedActionTraces | select(.name == "failed")
  >   '
  {
    "cat": "bar",
    "name": "failed",
    "ts": 0,
    "args": {
      "arg": "baz",
      "digest": "REDACTED"
    }
  }

An action failure and a trace collection failure must both be reported.

  $ cat >dune <<'EOF'
  > (rule
  >  (alias failed-invalid)
  >  (action
  >   (bash "mkdir $DUNE_ACTION_TRACE_DIR; echo invalid > $DUNE_ACTION_TRACE_DIR/trace.csexp; echo action-failed >&2; exit 1")))
  > EOF

  $ dune build @failed-invalid >output 2>&1
  [1]
  $ grep -E '^action-failed$|^Error: invalid action trace' output | sort
  Error: invalid action trace in
  action-failed
