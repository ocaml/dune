An inherited DUNE_DIR_LOCATIONS entry with an unknown section name should be
reported as a user error instead of crashing Dune with an uncaught exception.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using dune_site 0.1)
  > (package (name foo) (sites (share data)))
  > EOF
  $ cat > dune <<'EOF'
  > (rule (alias check) (action (echo ok)))
  > EOF
  $ cat > format.ml <<'EOF'
  > let () =
  >   let sep = if Sys.win32 then ";" else ":" in
  >   Printf.printf "foo%sbogus%s/tmp\n" sep sep
  > EOF
  $ bad=$(ocaml format.ml)
  $ DUNE_DIR_LOCATIONS="$bad" dune build @check > output 2>&1
  [1]
  $ grep '^Error:' output | head -n 1 | sed 's/;/:/g'
  Error: exception Invalid_argument("Dune-site: Unknown section bogus")
