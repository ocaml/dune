A package dependency should make a plugin available without building @install.

  $ unset DUNE_DIR_LOCATIONS
  $ write_sites_plugin_app_dune 3.20 '(package app)'
  $ write_sites_plugin_app_sources
  $ cat > app.ml <<'EOF'
  > let () =
  >   let module Plugins = Sites.Plugins.Plugins in
  >   Printf.printf "plugin site configured: %b\n%!" (Plugins.paths <> []);
  >   List.iter print_endline (Plugins.list ());
  >   Plugins.load_all ()
  > EOF
  $ mkdir plugin
  $ cat > plugin/dune-project <<'EOF'
  > (lang dune 3.20)
  > (using dune_site 0.1)
  > (package (name plugin1) (depends app))
  > EOF
  $ write_sites_plugin_dune
  $ write_sites_plugin_impl
  $ cat >> dune <<'EOF'
  > (rule
  >  (alias with-plugin)
  >  (deps (package app) (package plugin1))
  >  (action (run app)))
  > (rule
  >  (alias without-plugin)
  >  (deps (package app))
  >  (action (run app)))
  > EOF

  $ dune build @with-plugin
  plugin site configured: true
  plugin1
  Registration of Plugin1
  $ dune build @without-plugin
  plugin site configured: false

An unrelated package included by an inline test should not hide the plugin's
libraries from the test.

  $ echo '(package (name extra))' >> dune-project
  $ echo extra > extra.txt
  $ echo '((package extra))' > extra-deps.sexp
  $ cat >> dune <<'EOF'
  > (install (package extra) (section share) (files extra.txt))
  > (library
  >  (name backend)
  >  (modules ())
  >  (inline_tests.backend
  >   (generate_runner (echo "let () = exit (Sys.command \"app\")"))))
  > (library
  >  (name check)
  >  (modules ())
  >  (inline_tests
  >   (backend backend)
  >   (modes byte)
  >   (deps (package app) (package plugin1) (include extra-deps.sexp))))
  > EOF
  $ dune runtest > output 2>&1
  $ grep -E '^(plugin site configured:|plugin1$|Registration)' output
  plugin site configured: true
  plugin1
  Registration of Plugin1

A prebuilt install tree must not make the same plugin appear twice or leak
into actions that do not depend on the plugin package.

  $ cat >> dune <<'EOF'
  > (rule
  >  (target plugin-list)
  >  (deps (package app) (package plugin1))
  >  (action (with-stdout-to %{target} (run app))))
  > (rule
  >  (target plugin-list-without)
  >  (deps (package app))
  >  (action (with-stdout-to %{target} (run app))))
  > EOF
  $ dune build @install
  $ dune build plugin-list plugin-list-without
  $ cat _build/default/plugin-list
  plugin site configured: true
  plugin1
  Registration of Plugin1
  $ cat _build/default/plugin-list-without
  plugin site configured: false

Reordering includes that supply libraries changes which implementation the
same plugin descriptor loads. Neither include contributes a site location.

  $ cat > app.ml <<'EOF'
  > let () =
  >   if List.mem "choose" (Sites.Plugins.Plugins.list ())
  >   then Sites.Plugins.Plugins.load "choose"
  >   else print_endline "plugin missing"
  > EOF
  $ echo 'requires = "choice"' > plugin/choice.META
  $ cat >> plugin/dune <<'EOF'
  > (install
  >  (package plugin1)
  >  (section (site (app plugins)))
  >  (files (choice.META as choose/META)))
  > EOF
  $ for name in first second; do
  >   echo "(package (name $name))" >> dune-project
  >   mkdir "$name"
  >   echo "let () = print_endline \"$name\"" > "$name/$name.ml"
  >   echo "plugin(byte) = \"$name.cma\"" > "$name/META.choice"
  >   cat > "$name/dune" <<EOF
  > (library (name $name) (modes byte))
  > (install
  >  (package $name)
  >  (section lib_root)
  >  (files (META.choice as choice/META) ($name.cma as choice/$name.cma)))
  > EOF
  >   echo "((package $name))" > "$name.sexp"
  > done
  $ cat >> dune <<'EOF'
  > (rule
  >  (target chosen-plugin)
  >  (deps (package app) (package plugin1)
  >   (include first.sexp) (include second.sexp))
  >  (action (with-stdout-to %{target} (run app))))
  > EOF
  $ dune build chosen-plugin
  $ cat _build/default/chosen-plugin
  first
  $ dune_cmd subst 'first.sexp\) \(include second.sexp' \
  >   'second.sexp) (include first.sexp' < dune > reordered
  $ mv reordered dune
  $ dune build chosen-plugin
  $ cat _build/default/chosen-plugin
  second
