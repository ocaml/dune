Forcing a build re-runs the actions attached to aliases, but not the other
anonymous actions, such as the dependency analysis of the modules (#16624).

  $ make_dune_project 3.0
  $ cat > dune <<EOF
  > (test (name t))
  > EOF
  $ cat > t.ml <<EOF
  > let () = print_endline (A.x ^ B.y)
  > EOF
  $ cat > a.ml <<EOF
  > let x = "a"
  > EOF
  $ cat > b.ml <<EOF
  > let y = "b"
  > EOF

  $ dune build @runtest
  ab
  $ dune build @runtest --force
  ab
  $ dune trace cat | jq_dune -r '
  >   processesBrief | .prog | sub("\\.opt$"; "")
  >   | select(. == "ocamldep" or . == "t.exe")' | sort
  ocamldep
  ocamldep
  ocamldep
  ocamldep
  t.exe
