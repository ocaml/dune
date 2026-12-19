Invoking a rule plugin in an ancestor directory of the plugin executable or
one of its library dependencies succeeds without a dependency cycle because
env, include_subdirs, directory targets, and melange.emit are read from
static stanzas only.

Case 1: the invocation is in the project root, an ancestor of the plugin
directory.

  $ mkdir -p root-case/plugin
  $ cat > root-case/dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ cat > root-case/plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Lwt_main.run (run (fun _ ->
  >     Lwt.return
  >       [ Sexp.List
  >           [ Sexp.atom "rule"
  >           ; List [ Sexp.atom "target"; Sexp.atom "from-root" ]
  >           ; List
  >               [ Sexp.atom "action"
  >               ; List
  >                   [ Sexp.atom "write-file"
  >                   ; Sexp.atom "from-root"
  >                   ; Quoted_string "ok\n"
  >                   ]
  >               ]
  >           ]
  >       ]))
  > EOF
  $ cat > root-case/plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix))
  > (plugin
  >  (name generate)
  >  (executable ./rules.exe))
  > EOF
  $ cat > root-case/dune <<'EOF'
  > (env (_ (flags :standard)))
  > (plugin.generate)
  > EOF
  $ (cd root-case && dune build from-root)
  $ cat root-case/_build/default/from-root
  ok

Case 2: the invocation is in an ancestor directory of a library that the
plugin executable depends on.

  $ mkdir -p dep-case/plugin dep-case/libs/helper
  $ cat > dep-case/dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ cat > dep-case/libs/helper/dune <<'EOF'
  > (library
  >  (name helper))
  > EOF
  $ cat > dep-case/libs/helper/helper.ml <<'EOF'
  > let message = "from-helper\n"
  > EOF
  $ cat > dep-case/plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Lwt_main.run (run (fun _ ->
  >     Lwt.return
  >       [ Sexp.List
  >           [ Sexp.atom "rule"
  >           ; List [ Sexp.atom "target"; Sexp.atom "from-libs" ]
  >           ; List
  >               [ Sexp.atom "action"
  >               ; List
  >                   [ Sexp.atom "write-file"
  >                   ; Sexp.atom "from-libs"
  >                   ; Quoted_string Helper.message
  >                   ]
  >               ]
  >           ]
  >       ]))
  > EOF
  $ cat > dep-case/plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix helper))
  > (plugin
  >  (name generate)
  >  (executable ./rules.exe))
  > EOF
  $ cat > dep-case/libs/dune <<'EOF'
  > (plugin.generate)
  > EOF
  $ (cd dep-case && dune build libs/from-libs)
  $ cat dep-case/_build/default/libs/from-libs
  from-helper
