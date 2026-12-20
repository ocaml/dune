Workspace library a needs locked library b to compile, and b needs a. Both
package dependencies are unconditional. Use a handwritten lockdir so the build
must diagnose the cycle independently of the solver.

  $ make_named_package_project a 3.26 b
  $ echo '(library (public_name a) (libraries b) (modes byte))' > dune
  $ echo 'let x = B.x' > a.ml
  $ mkdir _b
  $ (cd _b && make_named_package_project b 3.26 a)
  $ echo '(library (public_name b) (libraries a) (modes byte))' > _b/dune
  $ echo 'let x = A.x' > _b/b.ml
  $ make_lockdir
  $ make_lockpkg b <<EOF
  > (version 0.0.1)
  > (depends a)
  > (source (copy "$PWD/_b"))
  > (dune)
  > EOF

  $ dune build a.cma 2>&1 | censor
  Error: Dependency cycle between:
     library "a" in _build/default
  -> _build/_private/default/.packages/$DIGEST/lib/a/META
  -> _build/_private/default/.pkg/b/target
  -> library "a" in _build/default
  [1]
