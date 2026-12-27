A malformed macro synthesized by a rule plugin must not produce an inverted
character range in Template.Pform.payload_loc.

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
  >  (name a)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Lwt_main.run
  >     (run (fun _ ->
  >        Lwt.return
  >          [ Sexp.parse_single
  >              "(rule (target x) (action (echo %{lib-private:foo})))"
  >          ]))
  > EOF
  $ cat > use/dune <<'EOF'
  > (plugin.a)
  > EOF

  $ dune build use/x
  File "use/dune", line 1, characters 0-10:
  1 | (plugin.a)
      ^^^^^^^^^^
  Incorrect arguments for macro lib-private.
  Error: Expected two arguments separated by ':' but no ':' found.
  [1]
