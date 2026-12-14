Without [-strict] (OCaml < 5.7), ocamldep prints nothing and exits 0 when its
source file is missing. If the source copy in [_build] is deleted while
ocamldep runs, its empty output must not reach the shared cache.

See #16532.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/cache
  $ export GATE=$PWD/gate

Run ocamldep through a wrapper that blocks on the gate before processing [a.ml].

  $ export OCAMLFIND_CONF=$PWD/findlib.conf
  $ cat > findlib.conf <<EOF
  > ocamldep="$PWD/gated-ocamldep"
  > EOF
  $ cat > gated-ocamldep <<'EOF'
  > #!/usr/bin/env sh
  > case "$*" in *" a.ml") read _ < "$GATE" ;; esac
  > exec ocamldep "$@"
  > EOF
  $ chmod +x gated-ocamldep

  $ make_dune_project 3.25
  $ cat > dune <<'EOF'
  > (executable (name a))
  > EOF
  $ echo 'let () = print_int B.x' > a.ml
  $ echo 'let x = 42' > b.ml
  $ mkfifo gate

Delete the source copy of [a.ml] while ocamldep is blocked on the gate.

  $ dune build ./a.exe 2>&1 & pid=$!
  > exec 3> gate
  > rm _build/default/a.ml
  > exec 3>&-
  > wait $pid
  File "default/_unknown_", line 1, characters 0-0:
  Error: _build/default/a.ml: No such file or directory
  [1]

A fresh build must not restore ocamldep's empty output. The gate becomes an
empty file so ocamldep does not block.

  $ rm -rf _build gate
  $ touch gate
  $ dune build ./a.exe
  $ dune exec ./a.exe
  42
