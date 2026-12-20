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

Without package dependencies, an empty inherited binding should be normalized
to unset rather than rejected or passed through as empty.

  $ cat > main.ml <<'EOF'
  > let () =
  >   let env =
  >     match Sys.getenv_opt "DUNE_DIR_LOCATIONS" with
  >     | None -> "unset"
  >     | Some "" -> "empty"
  >     | Some _ -> "set"
  >   in
  >   Printf.printf "DUNE_DIR_LOCATIONS=%s, number of paths: %d\n"
  >     env (List.length Sites.Sites.data)
  > EOF
  $ cat >> dune <<'EOF'
  > (rule (alias staging-paths) (action (run ./main.exe)))
  > (rule
  >  (target staging-paths-empty)
  >  (action (with-stdout-to %{target} (run ./main.exe))))
  > (rule
  >  (target staging-paths-inherited)
  >  (action (with-stdout-to %{target} (run ./main.exe))))
  > EOF
  $ DUNE_DIR_LOCATIONS='' dune build staging-paths-empty > output 2>&1
  [1]
  $ grep '^Error:' output
  Error: Invalid env var DUNE_DIR_LOCATIONS=""

Build actions without package dependencies currently receive the staging
location, while dune exec should expose staging and deduplicate against an
inherited copy.

  $ unset DUNE_DIR_LOCATIONS
  $ dune build @staging-paths
  DUNE_DIR_LOCATIONS=set, number of paths: 1
  $ dune exec ./main.exe
  DUNE_DIR_LOCATIONS=set, number of paths: 1
  $ DUNE_DIR_LOCATIONS="$locations" dune exec ./main.exe
  DUNE_DIR_LOCATIONS=set, number of paths: 2
  $ staging=$(dune_cmd native-path "$PWD/_build/install/default/share/foo")
  $ staging_locations=$(dune exec ./encoder/locations.exe "$staging")
  $ DUNE_DIR_LOCATIONS="$staging_locations" dune build staging-paths-inherited
  $ cat _build/default/staging-paths-inherited
  DUNE_DIR_LOCATIONS=set, number of paths: 2
  $ DUNE_DIR_LOCATIONS="$staging_locations" dune exec ./main.exe
  DUNE_DIR_LOCATIONS=set, number of paths: 2
