Verify that (pkg enabled) in dune-workspace works alongside an (opam ...)
context without crashing: opam contexts have no lock directory path, so
Lock_dir.lock_dir_active must return false for them.

  $ mkdir mock-bin
  $ cat > mock-bin/opam <<'EOF'
  > #!/bin/sh
  > case "$1" in
  >   --version) echo "2.2.0" ;;
  >   config) printf '(("PATH" "%s") ("OPAM_SWITCH_PREFIX" "%s"))\n' "$PATH" "$PWD/fake-switch" ;;
  > esac
  > EOF
  $ chmod +x mock-bin/opam

  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (pkg enabled)
  > (context (opam (switch fake) (name opam-ctx)))
  > EOF
  $ cat > dune <<EOF
  > (dirs (:standard \ mock-bin))
  > (executable (name main) (modes byte))
  > EOF
  $ cat > main.ml <<EOF
  > let () = print_endline "from opam-ctx"
  > EOF
  $ PATH="$PWD/mock-bin:$PATH" dune build _build/opam-ctx/main.bc
  $ ./_build/opam-ctx/main.bc
  from opam-ctx
