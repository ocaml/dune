Reproduce #10839.

Dune file in OCaml syntax and a files directory should work

  $ make_lockdir

  $ make_lockpkg base-bytes <<EOF
  > (version base)
  > 
  > (depends ocamlfind)
  > EOF

  $ make_lockpkg ocamlfind <<EOF
  > (version 1)
  > EOF

  $ make_dune_project 3.26

  $ cat >dune <<EOF
  > (* -*- tuareg -*- *)
  > let () = Jbuild_plugin.V1.send ""
  > EOF

  $ dune build

  $ mkdir ${default_lock_dir}/ocamlfind.files
  $ touch ${default_lock_dir}/ocamlfind.files/foo.patch

  $ dune build

The workspace Dune file itself may also need the locked compiler. Its rules
must not be needed to materialize that compiler for the first time.

  $ mkdir workspace-script
  $ cd workspace-script
  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (* -*- tuareg -*- *)
  > let () = Jbuild_plugin.V1.send {|
  > (rule (target result) (action (write-file %{target} workspace-evaluated)))
  > |}
  > EOF
  $ make_lockdir
  $ echo '(ocaml script-compiler)' >> dune.lock/lock.dune
  $ mkdir _compiler
  $ cat > _compiler/ocaml <<EOF
  > #!/bin/sh
  > echo locked-compiler > "$PWD/compiler-used"
  > exec "$(command -v ocaml)" "\$@"
  > EOF
  $ cat > _compiler/ocamlc <<EOF
  > #!/bin/sh
  > exec "$(command -v ocamlc)" "\$@"
  > EOF
  $ chmod +x _compiler/ocaml _compiler/ocamlc
  $ make_lockpkg script-compiler <<EOF
  > (version 1.0)
  > (source (copy $PWD/_compiler))
  > (install
  >  (progn
  >   (system "mkdir -p %{bin}")
  >   (run cp ocamlc ocaml %{bin})))
  > EOF
  $ dune build result
  $ cat _build/default/result
  workspace-evaluated
  $ cat compiler-used
  locked-compiler
