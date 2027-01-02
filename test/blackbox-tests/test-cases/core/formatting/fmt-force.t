Record whether `dune fmt --force` re-runs the formatter when inputs have not
changed.

  $ make_dune_project 3.0
  $ touch .ocamlformat
  $ cat > foo.ml <<EOF
  > let x = 1
  > EOF

The first run invokes the formatter:

  $ dune fmt
  $ dune trace cat | jq_dune -r '
  >   processesBrief | select(.prog == "ocamlformat") | .prog'
  ocamlformat

Without `--force`, the formatter result is cached and not re-run:

  $ dune fmt
  $ dune trace cat | jq_dune -r '
  >   processesBrief | select(.prog == "ocamlformat") | .prog'

With `--force`, the formatter is still cached and not re-run:

  $ dune fmt --force
  $ dune trace cat | jq_dune -r '
  >   processesBrief | select(.prog == "ocamlformat") | .prog'
