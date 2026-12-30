Test resolving workspace executables via RPC when running "dune exec" while a
watch server is running (#13676).

  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > (package (name demo))
  > EOF

  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.25)
  > (context default)
  > (context (default (name alt)))
  > EOF

  $ cat > dune <<'EOF'
  > (executable
  >  (name foo)
  >  (public_name my_prog))
  > EOF

  $ cat > foo.ml <<'EOF'
  > let () =
  >   Printf.printf "foo (%s): %s\n"
  >     (Filename.basename (Filename.dirname Sys.executable_name))
  >     (String.concat " " (List.tl (Array.to_list Sys.argv)))
  > EOF

  $ mkdir sub
  $ cat > sub/dune <<'EOF'
  > (executable
  >  (name bar)
  >  (public_name sub_prog))
  > EOF
  $ echo 'let () = print_endline "bar from sub"' > sub/bar.ml

  $ mkdir extra-bin
  $ cat > extra-bin/client_only_tool <<'EOF'
  > #!/bin/sh
  > echo "from client PATH"
  > EOF
  $ chmod +x extra-bin/client_only_tool

Without a server, a relative executable path respects the explicit context:

  $ dune exec --context alt ./foo.exe sentinel
  foo (alt): sentinel

  $ start_dune

Running a public executable with --no-build before it is built:
  $ dune exec --no-build my_prog
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "my_prog" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  Error: Program 'my_prog' not found!
  [1]

Running a public executable builds and executes it:
  $ dune exec my_prog hello world
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "my_prog" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  Error: Program 'my_prog' not found!
  [1]

Running with --no-build after it has been built:
  $ dune exec --no-build my_prog cached
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "my_prog" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  Error: Program 'my_prog' not found!
  [1]

Running a public executable defined in a subdirectory:
  $ dune exec sub_prog
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "sub_prog" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  Error: Program 'sub_prog' not found!
  [1]

Running a public executable from a subdirectory:
  $ (cd sub && unset INSIDE_DUNE; dune exec my_prog from_sub) 2>/dev/null
  [1]

Private executable without ./ in a subdirectory suggests ./bar.exe:
  $ (cd sub && unset INSIDE_DUNE; dune exec bar.exe) 2> .#sub-err
  [1]
  $ grep -E '^(Error:|Hint:|Warning: As this)' .#sub-err
  Warning: As this is not the main instance of Dune it is unable to locate the
  Error: Program 'bar.exe' not found!

Running a public executable in a non-default context:
  $ dune exec --context alt my_prog in_alt
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "my_prog" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  Error: Program 'my_prog' not found!
  [1]

Private executable without ./ suggests ./foo.exe:
  $ dune exec foo.exe
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "foo.exe" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  Error: Program 'foo.exe' not found!
  [1]

Running a binary from PATH:
  $ dune exec echo "from system PATH"
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "echo" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  from system PATH

Running a binary only present in the client's PATH:
  $ PATH="$PWD/extra-bin:$PATH" dune exec client_only_tool
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "client_only_tool" within this project. Dune will attempt to
  resolve the executable's name within the tool groups and your PATH only.
  from client PATH

With a server, the same command currently runs the default executable
instead of the one from the requested context:

  $ dune exec --context alt ./foo.exe sentinel
  foo (default): sentinel

Adding a new public executable while the watch server is running:
  $ cat >> dune <<'EOF'
  > (executable
  >  (name added)
  >  (public_name added_prog))
  > EOF
  $ echo 'let () = print_endline "newly added"' > added.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ dune exec added_prog
  Warning: As this is not the main instance of Dune it is unable to locate the
  executable "added_prog" within this project. Dune will attempt to resolve the
  executable's name within the tool groups and your PATH only.
  Error: Program 'added_prog' not found!
  [1]

  $ stop_dune_quiet
