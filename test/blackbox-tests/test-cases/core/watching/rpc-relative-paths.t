RPC build requests interpret relative paths from the client's working directory.

Root discovery is disabled inside tests, so add a workspace file and unset
INSIDE_DUNE for commands run from subdirectories.

  $ make_dune_project_with_package 3.23 demo
  $ echo '(lang dune 3.23)' > dune-workspace
  $ cat > dune <<'EOF'
  > (rule
  >  (target rpc-build-target)
  >  (action (with-stdout-to %{target} (echo root))))
  > (rule
  >  (alias runtest)
  >  (target rpc-runtest-root)
  >  (action (with-stdout-to %{target} (echo root))))
  > (executable
  >  (name root))
  > (env
  >  (_ (binaries (root.exe as root_bin))))
  > (rule
  >  (target rpc-ws-target)
  >  (action (with-stdout-to %{target} (echo ws))))
  > EOF
  $ echo 'let ()=print_int (5+4)' > root.ml
  $ touch .ocamlformat

  $ mkdir sub
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (target rpc-build-target)
  >  (action (with-stdout-to %{target} (echo sub))))
  > (rule
  >  (target rpc-absolute-build-target)
  >  (action (with-stdout-to %{target} (echo absolute))))
  > (rule
  >  (alias runtest)
  >  (target rpc-runtest-sub)
  >  (action (with-stdout-to %{target} (echo sub))))
  > (executable
  >  (name nested))
  > (rule
  >  (target rpc-dep-target)
  >  (action (with-stdout-to %{target} (echo dep))))
  > (rule
  >  (target dev-target)
  >  (action (with-stdout-to %{target} (echo profile))))
  > (rule
  >  (target from-read)
  >  (action (with-stdout-to %{target} (echo read))))
  > (rule
  >  (target prefixed-from-read)
  >  (action (with-stdout-to %{target} (echo prefixed-read))))
  > EOF
  $ printf 'from-read' > sub/target-name
  $ echo 'let ()=print_int (6+5)' > sub/nested.ml

Start the server from a third directory so its working directory cannot affect
how it interprets the paths sent by the client.

  $ mkdir lib
  $ echo '(library (name mylib))' > lib/dune
  $ echo 'let x = 1' > lib/mylib.ml

  $ mkdir bin
  $ cat > bin/dune <<'EOF'
  > (executable (public_name tool_bin) (name tool))
  > EOF
  $ echo 'let () = print_endline "tool"' > bin/tool.ml

  $ mkdir server
  $ cat > server/dune <<'EOF'
  > (rule
  >  (target rpc-build-target)
  >  (action (with-stdout-to %{target} (echo server))))
  > (rule
  >  (alias runtest)
  >  (target rpc-runtest-server)
  >  (action (with-stdout-to %{target} (echo server))))
  > (executable
  >  (name server))
  > EOF
  $ echo 'let ()=print_int (7+6)' > server/server.ml

  $ cd server
  $ unset INSIDE_DUNE
  $ start_dune
  $ cd ..

A forwarded build resolves its target from the client's directory.

  $ (cd sub && unset INSIDE_DUNE; dune build rpc-build-target) 2>/dev/null
  $ find _build/default -name rpc-build-target -type f -print
  _build/default/sub/rpc-build-target

An absolute target inside the workspace is a build target too.

  $ (cd sub && unset INSIDE_DUNE; dune build "$PWD/rpc-absolute-build-target") 2>/dev/null
  $ find _build/default -name rpc-absolute-build-target -type f -print
  _build/default/sub/rpc-absolute-build-target

Exec also builds relative programs from the client's directory.

  $ (cd sub && dune exec ./nested.exe) >/dev/null 2>&1
  $ find _build/default -name nested.exe -type f -print
  _build/default/sub/nested.exe

The default target is also relative to the client's directory.

  $ (cd sub && dune build) 2>/dev/null
  $ find _build/default -name '*.exe' -type f -print
  _build/default/sub/nested.exe

A forwarded runtest request also uses the client's directory.

  $ (cd sub && unset INSIDE_DUNE; dune runtest) 2>/dev/null
  $ find _build/default -name 'rpc-runtest-*' -type f -print
  _build/default/sub/rpc-runtest-sub

Pform targets in forwarded builds from a subdirectory are not prefixed with the
client directory when they expand to workspace-relative paths, while relative
payloads are rebased to the workspace root.

  $ (cd sub && unset INSIDE_DUNE; dune build '%{bin:root_bin}') 2>.#err
  $ grep -E '^(Error:|Success)' .#err
  Success
  $ find _build/default -name 'root.exe' -type f -print
  _build/default/root.exe
  $ (cd sub && unset INSIDE_DUNE; dune build '%{bin:tool_bin}') 2>.#err
  [1]
  $ grep -E '^(Error:|Success)' .#err
  Error: Don't know how to build sub/./%{bin:tool_bin}
  Error: Build failed with 1 error.
  $ (cd sub && unset INSIDE_DUNE; dune build '%{lib-private:mylib:mylib.cma}') 2>.#err
  [1]
  $ grep -E '^(Error:|Success)' .#err
  Error: Don't know how to build sub/./%{lib-private:mylib:mylib.cma}
  Error: Build failed with 1 error.
  $ (cd sub && unset INSIDE_DUNE; dune build '%{workspace_root}/rpc-ws-target') 2>.#err
  [1]
  $ grep -E '^(Error:|Success)' .#err
  Error: Don't know how to build sub/./%{workspace_root}/rpc-ws-target
  Error: Build failed with 1 error.
  $ (cd sub && unset INSIDE_DUNE; dune build '%{dep:./rpc-dep-target}') 2>.#err
  [1]
  $ grep -E '^(Error:|Success)' .#err
  Error: No rule found for rpc-dep-target
  Error: Build failed with 1 error.
  $ (cd sub && unset INSIDE_DUNE; dune build '%{cmi:nested}') 2>.#err
  [1]
  $ grep -E '^(Error:|Success)' .#err
  Error: Module Nested does not exist.
  Error: Build failed with 1 error.
  $ (cd sub && unset INSIDE_DUNE; dune build '%{profile}-target') 2>.#err
  $ grep -E '^(Error:|Success)' .#err
  Success
  $ (cd sub && unset INSIDE_DUNE; dune build '%{read:target-name}') 2>.#err
  [1]
  $ grep -E '^(Error:|Success)' .#err
  Error: No rule found for target-name
  Error: Build failed with 1 error.
  $ (cd sub && unset INSIDE_DUNE; dune build 'prefixed-%{read:target-name}') 2>.#err
  [1]
  $ grep -E '^(Error:|Success)' .#err
  Error: No rule found for target-name
  Error: Build failed with 1 error.

The format RPC formats recursively from the client's directory.

  $ (cd sub && unset INSIDE_DUNE; dune fmt) 2>/dev/null
  $ cat root.ml
  let ()=print_int (5+4)
  $ cat sub/nested.ml
  let () = print_int (6 + 5)
  $ cat server/server.ml
  let ()=print_int (7+6)

  $ stop_dune_quiet
