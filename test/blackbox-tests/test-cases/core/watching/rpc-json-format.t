Structured JSON output via --format=json on `dune rpc build`, `dune diagnostics`,
and `dune rpc status`.

  $ export DUNE_CONFIG__LANDLOCK=disabled
  $ export TMPDIR="$(mktemp -d)"
  $ setup_xdg_runtime_dir

  $ make_dune_project 3.25

  $ cat > dune <<EOF
  > (executable
  >  (name main))
  > (rule
  >  (target actual)
  >  (action (write-file %{target} "actual\n")))
  > (rule
  >  (alias runtest)
  >  (action (diff expected actual)))
  > EOF

  $ cat > expected <<EOF
  > expected
  > EOF

  $ cat > foo.ml <<EOF
  > let x : int = 1
  > EOF

  $ cat > main.ml <<EOF
  > let () = print_int Foo.x
  > EOF

  $ start_dune

Clean build reports success with an empty diagnostics array, and `dune diagnostics`
returns an empty JSON array.

  $ with_timeout dune rpc build --wait --format=json main.exe
  {"outcome":"success","diagnostics":[]}

  $ with_timeout dune diagnostics --format=json
  []

`dune rpc status --format=json` returns the server socket and connected clients.

  $ with_timeout dune rpc status --format=json | jq '{
  >   has_where: (.where | type == "string" and length > 0),
  >   client_ids: [.clients[].id],
  >   has_build_method: ([.clients[].menu | select(. != null) | has("build")] | any)
  > }'
  {
    "has_where": true,
    "client_ids": [
      "status"
    ],
    "has_build_method": true
  }

  $ with_timeout dune rpc status --all --format=json | jq '
  > map({
  >   root,
  >   has_pid: (.pid | type == "number" and . > 0),
  >   clients
  > })'
  [
    {
      "root": ".",
      "has_pid": true,
      "clients": 1
    }
  ]

Introduce a type error in foo.ml. Building with --format=json exits with
status 1 and prints structured JSON diagnostics without ANSI escape sequences.

  $ cat > foo.ml <<EOF
  > let x : int = "hello"
  > EOF

  $ with_timeout dune rpc build --wait --format=json main.exe > build-err.json
  [1]

  $ jq '{
  >   outcome,
  >   count: (.diagnostics | length),
  >   first: (.diagnostics[0] | {
  >     severity,
  >     loc,
  >     has_ansi: (.message | contains("\u001b")),
  >     has_type_error: (.message | contains("string") and contains("int")),
  >     related,
  >     promotion
  >   })
  > }' build-err.json
  {
    "outcome": "failure",
    "count": 1,
    "first": {
      "severity": "error",
      "loc": {
        "file": "$TESTCASE_ROOT/foo.ml",
        "start": {
          "line": 1,
          "column": 14
        },
        "stop": {
          "line": 1,
          "column": 21
        }
      },
      "has_ansi": false,
      "has_type_error": true,
      "related": [],
      "promotion": []
    }
  }

`dune diagnostics --format=json` reports the same error with structured fields
including severity, loc, message, related, promotion, and directory.

  $ with_timeout dune diagnostics --format=json | jq --arg pwd "$PWD" '
  > map({
  >   severity,
  >   loc: (if .loc == null then null else .loc | .file |= ltrimstr($pwd + "/") end),
  >   has_ansi: (.message | contains("\u001b")),
  >   has_type_error: (.message | contains("string") and contains("int")),
  >   related,
  >   promotion,
  >   directory: (if .directory == null then null else (.directory | ltrimstr($pwd)) end)
  > })'
  [
    {
      "severity": "error",
      "loc": {
        "file": "foo.ml",
        "start": {
          "line": 1,
          "column": 14
        },
        "stop": {
          "line": 1,
          "column": 21
        }
      },
      "has_ansi": false,
      "has_type_error": true,
      "related": [],
      "promotion": [],
      "directory": ""
    }
  ]

A promotable diff failure populates the `promotion` field in `dune diagnostics`.

  $ with_timeout dune rpc build --wait --format=json '(alias runtest)' > diff-err.json
  [1]

  $ jq '{ outcome, count: (.diagnostics | length) }' diff-err.json
  {
    "outcome": "failure",
    "count": 1
  }

  $ with_timeout dune diagnostics --format=json | jq --arg pwd "$PWD" '
  > map({
  >   severity,
  >   promotion: (.promotion | map({
  >     in_build: (.in_build | ltrimstr($pwd + "/")),
  >     in_source: (.in_source | ltrimstr($pwd + "/"))
  >   }))
  > })'
  [
    {
      "severity": "error",
      "promotion": [
        {
          "in_build": "_build/.promotion-staging/expected",
          "in_source": "expected"
        }
      ]
    }
  ]

Fixing foo.ml and rebuilding clears diagnostics and returns success.

  $ cat > foo.ml <<EOF
  > let x : int = 2
  > EOF

  $ with_timeout dune rpc build --wait --format=json main.exe
  {"outcome":"success","diagnostics":[]}

  $ with_timeout dune diagnostics --format=json
  []

  $ stop_dune_quiet
