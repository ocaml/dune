Test that `dune monitor` redirects to `dune-monitor` and fails cleanly when
`dune-monitor` is unavailable.

  $ make_dune_project 3.25

When `dune-monitor` is available on PATH (or next to `dune`), `dune monitor`
forwards arguments (including `--flag=value` options and unambiguous subcommand
prefixes) to it:

  $ dune monitor --quit-on-disconnect
  Error: RPC server not running.
  [1]

  $ dune mon --root=. --quit-on-disconnect
  Error: RPC server not running.
  [1]

  $ dune monitor -- --help | head -n 1
  Usage: dune-monitor [OPTIONS]

`dune monitor --help=plain` and `dune monitor --version` are handled by `dune`
itself:

  $ dune monitor --help=plain | head -n 3
  NAME
         dune-monitor - Connect to a Dune RPC server and monitor it via
         dune-monitor.

  $ dune monitor --version
  n/a

`dune-monitor` has no `--version` option:

  $ dune monitor -- --version 2>&1 | grep -o "unknown option.*"
  unknown option '--version'.
  [2]

When `dune-monitor` is missing from both `dune`'s directory and PATH, `dune
monitor` reports an actionable installation hint:

  $ mkdir isolated-bin
  $ cp "$(command -v dune)" isolated-bin/dune
  $ PATH="" isolated-bin/dune monitor
  Error: The `dune-monitor` executable could not be found.
  Hint: Install the `dune-monitor` package (for example with `opam install
  dune-monitor`) or ensure `dune-monitor` is on your PATH.
  [1]

When a sibling `dune-monitor` exists next to `dune`, it is found even with an
empty PATH:

  $ cat > isolated-bin/dune-monitor <<'EOF'
  > #!/bin/sh
  > echo "sibling-monitor:$*"
  > EOF
  $ chmod +x isolated-bin/dune-monitor
  $ PATH="" isolated-bin/dune monitor --plain --root /tmp/x
  sibling-monitor:--plain --root /tmp/x

`dune monitor --version` reports the version of `dune` rather than that of
`dune-monitor`:

  $ PATH="" isolated-bin/dune monitor --version
  n/a
