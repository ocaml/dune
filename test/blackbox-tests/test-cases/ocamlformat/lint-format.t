Opting in with Dune 3.26 formats PPX lint corrections before promotion:

  $ make_dune_project 3.26
  $ echo '(format_generated_corrections true)' >> dune-project
  $ touch .ocamlformat
  $ cp -RL ../core/lint.t/correct_static_add .
  $ mkdir correct
  $ cat > correct/dune <<'EOF'
  > (library
  >  (name correct)
  >  (lint (pps correct_static_add)))
  > EOF
  $ printf '%s\n' 'let () = Printf.printf "%d\n"@@1+2' > correct/add.ml
  $ dune build @correct/lint --auto-promote
  File "correct/add.ml", line 1, characters 0-0:
  --- correct/add.ml
  +++ correct/add.ml.lint-corrected
  @@ -1 +1 @@
  -let () = Printf.printf "%d\n"@@1+2
  +let () = Printf.printf "%d\n" @@ 42
  Promoting _build/default/correct/add.ml.lint-corrected to correct/add.ml.
  [1]
  $ cat correct/add.ml
  let () = Printf.printf "%d\n" @@ 42
