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

Dune needs to run rocq to choose the mode of the theory, but rocq is a rule
of the same directory:

  $ dune build
  Error: Dependency cycle between:
     running theories/.bin/rocq c --config
  -> required by alias default
  [1]

With an explicit mode, the replacement is used:

  $ cat >theories/dune <<EOF
  > (rocq.theory
  >  (name Foo)
  >  (mode vo))
  > (env
  >  (_
  >   (binaries
  >    (../tools/myrocq.exe as rocq))))
  > EOF

  $ dune build 2>&1 | grep myrocq
  myrocq called
  [1]

The same works when the binaries field is in a parent directory:

  $ cat >theories/dune <<EOF
  > (rocq.theory
  >  (name Foo))
  > EOF
  $ cat >dune <<EOF
  > (env
  >  (_
  >   (binaries
  >    (tools/myrocq.exe as rocq))))
  > EOF

  $ dune build 2>&1 | grep myrocq
  myrocq called
  [1]
