When the same plugin name exists in more than one directory listed in
DUNE_DIR_LOCATIONS, Plugins.list should return it only once.

  $ unset DUNE_DIR_LOCATIONS
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using dune_site 0.1)
  > (package (name app) (sites (lib plugins)))
  > EOF
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (modules main sites)
  >  (libraries dune-site dune-site.plugins))
  > (generate_sites_module (module sites) (plugins (app plugins)))
  > (executable
  >  (name encode)
  >  (modules encode)
  >  (libraries dune-site.private))
  > EOF
  $ cat > main.ml <<'EOF'
  > let () = List.iter print_endline (Sites.Plugins.Plugins.list ())
  > EOF
  $ cat > encode.ml <<'EOF'
  > let () =
  >   let entries =
  >     List.init (Array.length Sys.argv - 1) (fun i ->
  >       { Dune_site_private.package = "app"
  >       ; section = Dune_section.Lib
  >       ; dir = Sys.argv.(i + 1)
  >       })
  >   in
  >   print_endline (Dune_site_private.encode_dune_dir_locations entries)
  > EOF
  $ mkdir -p dir1/plugins/plugin1 dir2/plugins/plugin1
  $ echo 'requires = ""' > dir1/plugins/plugin1/META
  $ echo 'requires = ""' > dir2/plugins/plugin1/META
  $ d1=$(dune_cmd native-path "$PWD/dir1")
  $ d2=$(dune_cmd native-path "$PWD/dir2")
  $ locations=$(dune exec ./encode.exe -- "$d1" "$d2")
  $ DUNE_DIR_LOCATIONS="$locations" dune exec ./main.exe
  plugin1
  plugin1
