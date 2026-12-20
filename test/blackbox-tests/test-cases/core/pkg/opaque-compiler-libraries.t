The locked packages left and right each install only a META file requiring
str. Although main depends on both packages, the linker should receive the
compiler's str archive only once.

  $ make_lockdir
  $ for p in left right; do
  > make_lockpkg $p <<EOF
  > (version 1.0)
  > (build
  >  (progn
  >   (write-file META "requires = \"str\"\n")
  >   (write-file $p.install "lib: [ \"META\" ]")))
  > EOF
  > done
  $ make_named_package_project main 3.26 left right
  $ echo '(executable (name main) (libraries left right))' > dune
  $ echo 'let () = print_endline (Str.global_replace (Str.regexp "a") "b" "aaa")' > main.ml
  $ dune build main.exe
  $ dune trace cat | jq_dune '
  >   processes | .args
  >   | select(targets | any(pathMatches("main.exe")))
  >   | [.process_args[]
  >      | select(pathMatches("str.cmxa") or pathMatches("str.cma"))]
  >   | length
  > '
  1
  $ _build/default/main.exe
  bbb
