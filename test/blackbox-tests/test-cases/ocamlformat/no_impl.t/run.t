Test the (dialect ...) stanza inside the `dune-project` file.

  $ dune exec ./main.exe

  $ dune build @fmt
  Formatting ./main.mfi

  $ dune trace cat | jq_dune -r '
  >   processes
  > | select(.args.prog | basename == "ocamlformat")
  > | .args.process_args | join(" ")
  > ' | sort
  --impl ./fmt.ml
  --impl ./main.ml

Omitting the implementation kind is rejected before Dune 3.9.

  $ rm dune-project
  $ cat > dune-project <<'EOF'
  > (lang dune 3.8)
  > (dialect
  >  (name mlfi)
  >  (interface (extension mfi)))
  > EOF
  $ dune build
  File "dune-project", lines 2-4, characters 0-51:
  2 | (dialect
  3 |  (name mlfi)
  4 |  (interface (extension mfi)))
  Error: omitting (implementation) in dialects is only available since version
  3.9 of the dune language. Please update your dune-project file to have (lang
  dune 3.9).
  [1]
