Both the workspace executable and a library mounted from the lock directory
request the same instrumentation backend. Use a source-to-source driver so
that the locked build does not need ppxlib.

  $ make_hello_backend '(ppx.driver (main Hello_ppx.main))'
  $ cat > ppx/hello_ppx.ml <<'EOF'
  > let main () =
  >   let input = ref "" and output = ref "" in
  >   Arg.parse
  >     [ "--impl", Arg.Set_string input, ""
  >     ; "-o", Arg.Set_string output, ""
  >     ; "--cookie", Arg.String ignore, ""
  >     ; "--as-ppx", Arg.Unit ignore, ""
  >     ] ignore "";
  >   let ic = open_in_bin !input and oc = open_out_bin !output in
  >   output_string oc "let () = Hello.hello __MODULE__\n";
  >   output_string oc (really_input_string ic (in_channel_length ic));
  >   close_in ic;
  >   close_out oc
  > EOF

  $ make_mounted_foo _foo
  $ mkdir _foo
  $ (cd _foo && make_dune_project_with_package 3.25 foo)
  $ cat > _foo/dune <<'EOF'
  > (library
  >  (public_name foo)
  >  (modes byte)
  >  (instrumentation (backend hello)))
  > EOF
  $ echo 'let message = "Foo is linked"' > _foo/foo.ml

  $ echo '(wrapped_executables false)' >> dune-project
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (modes byte)
  >  (libraries foo)
  >  (instrumentation (backend hello)))
  > EOF
  $ echo 'let () = print_endline Foo.message' > main.ml

  $ dune build main.exe
  $ _build/default/main.exe
  Foo is linked

The command-line flag instruments only the workspace executable.

  $ dune build --instrument-with hello main.exe
  $ _build/default/main.exe
  Hello from Main!
  Foo is linked
