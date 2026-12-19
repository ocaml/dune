Test forwarding `dune exec -x <toolchain>` to a running watch server.

  $ unset OCAMLFIND_TOOLCHAIN
  $ unset OCAMLFIND_CONF
  $ make_dune_project 3.23
  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.23)
  > (context (default (targets foo)))
  > EOF
  $ cat > dune <<'EOF'
  > (executable (name hello))
  > EOF
  $ cat > hello.ml <<'EOF'
  > let () =
  >   Printf.printf "context=%s\n"
  >     (Filename.basename (Filename.dirname Sys.executable_name));
  >   match Sys.getenv_opt "OCAMLPATH" with
  >   | None -> ()
  >   | Some p ->
  >     let first =
  >       match String.index_opt p (if Sys.win32 then ';' else ':') with
  >       | None -> p
  >       | Some i -> String.sub p 0 i
  >     in
  >     Printf.printf "staging=%s\n" (Filename.basename (Filename.dirname first))
  > EOF

  $ actualocamlc="$(command -v ocamlc)"
  $ mkdir -p etc/findlib.conf.d
  $ cat > etc/findlib.conf <<EOF
  > path=""
  > ocamlc="$actualocamlc"
  > EOF
  $ cat > etc/findlib.conf.d/foo.conf <<EOF
  > path(foo)=""
  > ocamlc(foo)="$actualocamlc"
  > EOF
  $ export OCAMLFIND_CONF="$PWD/etc/findlib.conf"

  $ start_dune

  $ dune exec -x foo ./hello.exe 2>.#err
  [1]
  $ grep -E '^Error:' .#err || true
  Error: _build/foo/hello.exe refers to unknown build context: foo
  Error: Build failed with 1 error.
  $ dune exec -x foo --no-build ./hello.exe 2>.#err
  [1]
  $ grep -E '^Error:' .#err || true
  Error: Program './hello.exe' isn't built yet. You need to build it first or

  $ stop_dune_quiet
