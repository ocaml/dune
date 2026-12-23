Test the (dialect ...) stanza inside the dune-project file.

  $ dune exec ./main.exe

  $ dune build @fmt
  Formatting ./main.mf

  $ dune trace cat | jq_dune -r '
  >   processes
  > | select(.args.prog | basename == "ocamlformat")
  > | .args.process_args | join(" ")
  > ' | sort
  --impl ./fmt.ml
