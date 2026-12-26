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
  File "theories/dune", lines 1-2, characters 0-25:
  1 | (rocq.theory
  2 |  (name Foo))
  Error: Dune cannot run rocq to choose the mode of this stanza, because rocq
  is set by the (binaries) field of an env stanza in the same directory.
  Hint: Add a (mode ...) field to this stanza, or move the binaries field to an
  env stanza in a parent directory.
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
