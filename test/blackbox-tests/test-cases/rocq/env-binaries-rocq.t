Replace rocq with a binary built in the workspace, using (env (binaries ...))
in the directory of the theory. See #11190.

  $ make_rocq_project 3.23 0.13

  $ mkdir tools theories
  $ cat >tools/dune <<EOF
  > (executable (name myrocq))
  > EOF
  $ cat >tools/myrocq.ml <<EOF
  > let () = prerr_endline "myrocq called"; exit 1
  > EOF

  $ cat >theories/dune <<EOF
  > (rocq.theory
  >  (name Foo))
  > (env
  >  (_
  >   (binaries
  >    (../tools/myrocq.exe as rocq))))
  > EOF
  $ echo 'Definition a := 1.' > theories/a.v

  $ dune build 2>&1 | grep -e 'Internal error' -e 'dependency cycle' -e 'myrocq'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("internal dependency cycle",
  [1]
