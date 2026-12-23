Reproduce a pre-existing Code_error when (pkg enabled) is set in
dune-workspace alongside an (opam ...) context: Lock_dir.lock_dir_active
returns true unconditionally under (pkg enabled), and Lock_dir.get then
fails because opam contexts have no lock directory path.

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
  $ PATH="$PWD/mock-bin:$PATH" dune build _build/opam-ctx/main.bc 2>&1 \
  >   | sed '/^Raised at/,/^-> required by/{/^-> required by/!d;}'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("No lock dir path for context available", { context = "opam-ctx" })
  -> required by ("lock-dir-get", ())
  -> required by ("check-lock-dir", ())
  -> required by ("gen-rules", In_build_dir "opam-ctx")
  -> required by ("load-dir", In_build_dir "opam-ctx")
  
  I must not crash.  Uncertainty is the mind-killer. Exceptions are the
  little-death that brings total obliteration.  I will fully express my cases. 
  Execution will pass over me and through me.  And when it has gone past, I
  will unwind the stack along its path.  Where the cases are handled there will
  be nothing.  Only I will remain.
  [1]
