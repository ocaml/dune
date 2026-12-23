A rule plugin that recursively invokes itself without terminating must fail
with a User_error rather than looping indefinitely.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ mkdir plugin use
  $ cat > plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix))
  > (plugin
  >  (name loop)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Lwt_main.run
  >     (run (fun _ -> Lwt.return [ Sexp.List [ Sexp.atom "plugin.loop" ] ]))
  > EOF
  $ cat > use/dune <<'EOF'
  > (plugin.loop)
  > EOF

  $ dune build plugin/rules.exe
  $ "$timeout" 2 dune build use
  File "use/dune", line 1, characters 0-13:
  1 | (plugin.loop)
      ^^^^^^^^^^^^^
  Error: Rule plugin "loop" exceeded the maximum recursion depth (64)
  [1]
