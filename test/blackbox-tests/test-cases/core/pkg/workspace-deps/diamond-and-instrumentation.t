Diamond dependency `app -> (mylock, myws)` and `--instrument-with`:
- A workspace executable can link both a locked library `mylock` (which
depends on workspace library `myws`) and `myws` directly without conflict.
- `--instrument-with` works cleanly when `Scope.DB` uses workspace fallback.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name myws))
  > (package (name myinst))
  > (package (name app) (depends mylock myws))
  > EOF

  $ mkdir myws myinst app
  $ cat > myws/dune <<EOF
  > (library
  >  (public_name myws)
  >  (modules myws))
  > EOF
  $ cat > myws/myws.ml <<EOF
  > let x = 20
  > EOF

  $ cat > myinst/dune <<EOF
  > (library
  >  (public_name myinst)
  >  (modules myinst)
  >  (instrumentation.backend (ppx myinst.ppx)))
  > (library
  >  (public_name myinst.ppx)
  >  (name myinst_ppx)
  >  (kind ppx_rewriter)
  >  (ppx.driver (main Myinst_ppx.main))
  >  (modules myinst_ppx))
  > EOF
  $ cat > myinst/myinst.ml <<EOF
  > let tag = "instrumented"
  > EOF
  $ cat > myinst/myinst_ppx.ml <<EOF
  > let main () =
  >   let out = ref "" in
  >   let inp = ref "" in
  >   let i = ref 1 in
  >   while !i < Array.length Sys.argv do
  >     if Sys.argv.(!i) = "-o" then (out := Sys.argv.(!i + 1); i := !i + 2)
  >     else if String.length Sys.argv.(!i) > 0 && Sys.argv.(!i).[0] = '-' then i := !i + 1
  >     else (inp := Sys.argv.(!i); i := !i + 1)
  >   done;
  >   let ic = open_in_bin !inp in
  >   let contents = really_input_string ic (in_channel_length ic) in
  >   close_in ic;
  >   let oc = open_out_bin !out in
  >   output_string oc "let () = print_endline \"instrumented\"\n";
  >   output_string oc contents;
  >   close_out oc
  > EOF

  $ sources="$TMPDIR/ws_diamond_sources"
  $ mkdir -p "$sources/mylock"
  $ cat > "$sources/mylock/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/myws" ]; then echo "$d/myws"; break; fi
  > done)"
  > cat > mylock.ml <<ML
  > let y = Myws.x + 2
  > ML
  > ocamlc -I "$libdir" -a -o mylock.cma mylock.ml
  > cat > META <<META
  > requires = "myws"
  > archive(byte) = "mylock.cma"
  > META
  > cat > mylock.install <<INST
  > lib: [ "META" "mylock.cmi" "mylock.cma" ]
  > INST
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends myws)
  > (source (copy "$sources/mylock"))
  > (build (run sh build.sh))
  > EOF

  $ cat > app/dune <<EOF
  > (executable
  >  (name app)
  >  (modes byte)
  >  (libraries mylock myws)
  >  (instrumentation (backend myinst)))
  > EOF
  $ cat > app/app.ml <<EOF
  > let () = Printf.printf "%d\n" (Myws.x + Mylock.y)
  > EOF

1. Diamond link without instrumentation:

  $ dune exec ./app/app.bc
  42

2. Diamond link with `--instrument-with myinst`:

  $ dune exec --instrument-with myinst ./app/app.bc
  instrumented
  42
