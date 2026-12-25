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
  Error: Program 'my_prog' isn't built yet. You need to build it first or
  remove the '--no-build' option.
  [1]

Running a public executable builds and executes it:
  $ dune exec my_prog hello world
  foo (default): hello world

Running with --no-build after it has been built:
  $ dune exec --no-build my_prog cached
  foo (default): cached

Running a public executable defined in a subdirectory:
  $ dune exec sub_prog
  bar from sub

Running a public executable from a subdirectory:
  $ (cd sub && unset INSIDE_DUNE; dune exec my_prog from_sub) 2>/dev/null
  foo (default): from_sub

Private executable without ./ in a subdirectory suggests ./bar.exe:
  $ (cd sub && unset INSIDE_DUNE; dune exec bar.exe) 2> .#sub-err
  [1]
  $ grep -E '^(Error:|Hint:|Warning: As this)' .#sub-err
  Error: Program 'bar.exe' not found!
  Hint: did you mean ./bar.exe?

Running a public executable in a non-default context:
  $ dune exec --context alt my_prog in_alt
  foo (alt): in_alt

Private executable without ./ suggests ./foo.exe:
  $ dune exec foo.exe
  Error: Program 'foo.exe' not found!
  Hint: did you mean ./foo.exe?
  [1]

Running a binary from PATH:
  $ dune exec echo "from system PATH"
  from system PATH

Running a binary only present in the client's PATH:
  $ PATH="$PWD/extra-bin:$PATH" dune exec client_only_tool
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
  newly added

  $ stop_dune_quiet
