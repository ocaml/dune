Test that targets aren't re-promoted if they are up to date.

  $ umask 022
  $ make_dune_project 3.26
  $ cat >dune <<EOF
  > (rule
  >  (targets promoted)
  >  (mode promote)
  >  (action (with-stdout-to promoted (echo "Hello, world!"))))
  > EOF

  $ showPromotions() {
  > dune trace cat | jq 'select(.name == "promote") | .args' || true
  > }

  $ dune build promoted
  $ showPromotions
  {
    "src": "_build/default/promoted",
    "dst": "promoted"
  }
  $ cat promoted
  Hello, world!

Dune doesn't promote the file again if it's unchanged.

  $ dune build promoted
  $ showPromotions
  $ cat promoted
  Hello, world!

Dune promotes the file again if it's changed and restores read-only permissions.

  $ dune_cmd stat permissions promoted
  444
  $ chmod +w promoted
  $ echo hi > promoted
  $ dune build promoted
  $ showPromotions
  {
    "src": "_build/default/promoted",
    "dst": "promoted"
  }
  $ cat promoted
  Hello, world!
  $ dune_cmd stat permissions promoted
  444

Now test behaviour for executables, which use artifact substitution.

  $ git init --quiet

  $ cat >dune <<EOF
  > (executable
  >  (name hello)
  >  (libraries dune-build-info)
  >  (promote))
  > EOF

  $ cat >hello.ml <<EOF
  > print_endline "Hello, World!";
  > (match Build_info.V1.version () with
  >   | Some _ -> print_endline "Has version info"
  >   | None -> print_endline "Has no version info")
  > EOF

  $ dune build hello.exe

  $ showPromotions
  {
    "src": "_build/default/hello.exe",
    "dst": "hello.exe"
  }

  $ ./hello.exe
  Hello, World!
  Has version info
  $ dune_cmd stat permissions hello.exe
  755

Bug: Dune currently re-promotes versioned executables on every restart.

# CR-someday amokhov: Fix this.

  $ dune build hello.exe

  $ showPromotions
  {
    "src": "_build/default/hello.exe",
    "dst": "hello.exe"
  }
  $ dune_cmd stat permissions hello.exe
  755
