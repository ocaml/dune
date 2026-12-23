DUNE_RPC passed to a rule plugin should be an absolute path so plugins that
change working directory (or live in a symlinked directory) can still connect.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ mkdir -p plugin/sub use
  $ cat > plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix))
  > (plugin
  >  (name gen)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Sys.chdir "sub";
  >   Lwt_main.run
  >     (run (fun _ ->
  >        Lwt.return
  >          [ Sexp.parse_single
  >              "(rule (target hello) (action (write-file hello ok)))"
  >          ]))
  > EOF
  $ cat > use/dune <<'EOF'
  > (plugin.gen)
  > EOF

  $ dune build use/hello
  $ cat _build/default/use/hello
  ok
