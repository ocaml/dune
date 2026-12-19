A rule plugin may generate multiple stanzas while only being started once.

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
  >  (name generate)
  >  (executable ./rules.exe))
  > EOF

  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let load_rules req =
  >   let target = Request.decode Sexp.Decoder.string req in
  >   [ Sexp.List
  >       [ Sexp.atom "rule"
  >       ; List [ Sexp.atom "target"; Sexp.atom target ]
  >       ; List
  >           [ Sexp.atom "action"
  >           ; List
  >               [ Sexp.atom "with-stdout-to"
  >               ; Sexp.atom target
  >               ; List [ Sexp.atom "echo"; Sexp.atom target ]
  >               ]
  >           ]
  >       ]
  >   ]
  > ;;
  > let () =
  >   prerr_endline "rules plugin started";
  >   Lwt_main.run (run (Lwt.wrap1 load_rules))
  > ;;
  > EOF

  $ cat > use/dune <<'EOF'
  > (plugin.generate first)
  > (plugin.generate second)
  > EOF

  $ dune build use/first use/second
  rules plugin started
  $ for target in first second; do cat "_build/default/use/$target"; echo; done
  first
  second

Plugin lifecycle events use the ordinary trace category filter.

  $ DUNE_TRACE=build dune build use/first use/second
  rules plugin started
  $ trace_jq '[.[] | select(.name | startswith("rule-plugin-"))] | length'
  0

Guarding the invocation prevents the plugin from starting in other profiles.

  $ cat > use/dune <<'EOF'
  > (enabled_if (= %{profile} dev)
  >  (plugin.generate first))
  > (enabled_if (= %{profile} release)
  >  (rule (write-file first release)))
  > EOF
  $ dune build use/first
  rules plugin started
  $ cat _build/default/use/first; echo
  first
  $ dune build --profile release use/first
  $ cat _build/default/use/first; echo
  release

Guarding the plugin definition with (expand_if ...) skips all invocations
without building or starting the plugin executable when the condition is false.

  $ cat > plugin/dune <<'EOF'
  > (enabled_if (= %{profile} dev)
  >  (executable
  >   (name rules)
  >   (libraries dune-rules-plugin-lwt lwt.unix)))
  > (plugin
  >  (name generate)
  >  (executable ./rules.exe)
  >  (expand_if (= %{profile} dev)))
  > (plugin
  >  (name inactive)
  >  (executable ./does_not_exist.exe)
  >  (expand_if false))
  > EOF
  $ cat > use/dune <<'EOF'
  > (plugin.generate first)
  > (plugin.inactive unused)
  > (enabled_if (= %{profile} release)
  >  (rule (write-file first from-release)))
  > EOF
  $ dune build use/first
  rules plugin started
  $ cat _build/default/use/first; echo
  first
  $ dune build --profile release use/first
  $ cat _build/default/use/first; echo
  from-release
