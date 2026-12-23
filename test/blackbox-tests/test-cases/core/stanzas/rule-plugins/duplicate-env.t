A rule plugin returning an (env ...) stanza in a directory that already has a
static (env ...) stanza must produce a clean User_error rather than crashing
with Code_error "multiple env stanzas in directory".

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
  >  (name gen)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Lwt_main.run
  >     (run (fun _ ->
  >        Lwt.return
  >          [ Sexp.parse_single "(env (_ (flags :standard -w -a)))" ]))
  > EOF
  $ cat > use/dune <<'EOF'
  > (env (_ (flags :standard)))
  > (plugin.gen)
  > EOF

  $ dune build use
  File "use/dune", line 2, characters 0-12:
  2 | (plugin.gen)
      ^^^^^^^^^^^^
  Error: The 'env' stanza cannot appear more than once
  [1]
