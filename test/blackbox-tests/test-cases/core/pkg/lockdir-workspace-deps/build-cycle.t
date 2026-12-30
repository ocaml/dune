Workspace library a needs locked library b to compile, and b needs a. Both
package dependencies are unconditional. Use handwritten lockdirs so the build
must diagnose the cycle independently of the solver.

  $ mkdir native _b
  $ (cd native && make_named_package_project a 3.26 b)
  $ echo '(library (public_name a) (libraries b) (modes byte))' > native/dune
  $ echo 'let x = B.x' > native/a.ml
  $ cp -R native opaque
  $ (cd _b && make_named_package_project b 3.26 a)
  $ echo '(library (public_name b) (libraries a) (modes byte))' > _b/dune
  $ echo 'let x = A.x' > _b/b.ml
  $ make_backend_lockdirs b "$PWD/_b"
  $ for backend in native opaque; do
  >   echo '(depends a)' >> "$backend/dune.lock/b.pkg"
  > done

  $ (cd native && dune build a.cma)
  Error: Dependency cycle between:
     library "a" in _build/default
  -> library "b" in _build/default/.pkg/b
  -> library "a" in _build/default
  [1]

  $ (cd opaque && dune build a.cma)
  Error: Dependency cycle between packages:
     a
  -> b
  -> a
  -> required by library "a" in _build/default
  [1]
