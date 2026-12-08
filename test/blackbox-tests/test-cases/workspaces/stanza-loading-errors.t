One context produces a valid install stanza with an invalid binary destination.
Another produces a stanza that cannot be decoded.

  $ make_dune_project 3.13
  $ echo '(package (name example))' >> dune-project
  $ touch tool
  $ cat > dune <<'EOF'
  > (* -*- tuareg -*- *)
  > let () =
  >   Jbuild_plugin.V1.send
  >     (if Jbuild_plugin.V1.context = "bad-stanza" then "(unknown_stanza)"
  >      else "(install (section bin) (files (tool as ../../tool)))")
  > EOF

With just the default context, Dune checks the install destination.

  $ dune build > log 2>&1
  [1]
  $ grep -E '^(Error|Warning):' log | sort
  Error: path outside the workspace: ../../tool from .
  Warning: The destination path ../../tool begins with .. which will become an

With both contexts, Dune reports the stanza error as well as the default
context's install diagnostics.

  $ make_two_context_workspace 3.13 bad-stanza
  $ dune build > log 2>&1
  [1]
  $ grep -E '^(Error|Warning):' log | sort
  Error: Unknown constructor unknown_stanza
  Error: path outside the workspace: ../../tool from .
  Warning: The destination path ../../tool begins with .. which will become an
