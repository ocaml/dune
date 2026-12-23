A package dependency's site data should take precedence over inherited
locations without hiding files that are only available there.

  $ write_package_site_test_project
  $ cat >> dune <<'EOF'
  > (rule
  >  (alias runtest)
  >  (deps (package foo))
  >  (action (run main foo.txt fallback.txt)))
  > (rule
  >  (alias empty-fallback)
  >  (deps (package foo))
  >  (action (run main foo.txt)))
  > EOF
  $ mkdir -p inherited/data encoder
  $ echo inherited > inherited/data/foo.txt
  $ echo fallback > inherited/data/fallback.txt
  $ cat > encoder/dune <<'EOF'
  > (executable (name locations) (libraries dune-site.private))
  > EOF
  $ cat > encoder/locations.ml <<'EOF'
  > let () =
  >   let entry =
  >     { Dune_site_private.package = "foo"
  >     ; section = Dune_section.Share
  >     ; dir = Sys.argv.(1)
  >     }
  >   in
  >   print_endline (Dune_site_private.encode_dune_dir_locations [entry])
  > EOF
  $ inherited=$(dune_cmd native-path "$PWD/inherited")
  $ locations=$(dune exec ./encoder/locations.exe "$inherited")
  $ DUNE_DIR_LOCATIONS="$locations" dune runtest
  foo.txt: inherited
  fallback.txt: fallback

An empty inherited binding should be equivalent to an unset binding, but
is rejected before the action runs.

  $ DUNE_DIR_LOCATIONS='' dune build @empty-fallback > output 2>&1
  [1]
  $ grep '^Error:' output
  Error: Invalid env var DUNE_DIR_LOCATIONS=""

Without package dependencies, an inherited copy of the staging location
shows up as a duplicate path.

  $ cat > main.ml <<'EOF'
  > let () =
  >   let paths = Sites.Sites.data in
  >   Printf.printf "number of paths: %d\n" (List.length paths)
  > EOF
  $ echo '(rule (alias staging-paths) (action (run ./main.exe)))' >> dune
  $ staging=$(dune_cmd native-path "$PWD/_build/install/default/share/foo")
  $ locations=$(dune exec ./encoder/locations.exe "$staging")
  $ DUNE_DIR_LOCATIONS="$locations" dune build @staging-paths
  number of paths: 2
