Lookup narrowing to the (depends ...) closure, as in [transitive-deps.t], is
independent of how the transitive dependency is built. Beyond that test, the
leaf [transitive] is a Dune project built natively or by an opaque recipe, and
this test checks that a native [transitive] runs no recipe yet still installs
its binary, and (for the opaque case only) that the declared dependencies
are not added to $PATH.

Both lock directories lock the same [transitive] source, which installs
[transitive-bin]:

  $ mkdir -p _transitive native opaque
  $ (cd _transitive && make_dune_project_with_package 3.25 transitive)
  $ echo '(install (section bin) (files transitive-bin))' > _transitive/dune
  $ printf '#!/bin/sh\necho from transitive\n' > _transitive/transitive-bin
  $ chmod +x _transitive/transitive-bin
  $ make_backend_lockdirs transitive "$PWD/_transitive"

The rest of the setup, a reduced [transitive-deps.t] one, is shared by both
lock directories: [direct] (depends on [transitive]) installs [direct-bin],
[other] installs [other-bin], and the project depends only on [direct]:

  $ cd native
  $ make_lockpkg direct <<'EOF'
  > (version 0.0.1)
  > (depends transitive)
  > (build
  >  (progn
  >   (system "touch direct-bin")
  >   (system "echo 'bin: [ \"direct-bin\" ]' > direct.install")))
  > EOF
  $ make_lockpkg other <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "touch other-bin")
  >   (system "echo 'bin: [ \"other-bin\" ]' > other.install")))
  > EOF
  $ make_dune_project 3.26
  $ cat >> dune-project <<'EOF'
  > (package (allow_empty) (name my-pkg) (dir .) (depends direct))
  > EOF
  $ echo '(rule (with-stdout-to path-output (bash "echo $PATH")))' > dune
  $ for b in direct transitive other; do
  >   echo "(rule (with-stdout-to $b-out (echo %{bin-available:$b-bin})))"
  > done >> dune
  $ cd ..
  $ cp native/dune-project native/dune opaque
  $ cp native/dune.lock/direct.pkg native/dune.lock/other.pkg opaque/dune.lock

Each check prints whether [direct-bin] (direct dep), [transitive-bin] and
[other-bin] (package not in the deps closure) are available:

  $ check() (
  >   cd "$1"
  >   dune build @all
  >   for out in direct transitive other; do
  >     echo "$(cat _build/default/$out-out)"
  >   done
  > )

  $ check native
  true
  false
  false
  $ check opaque
  true
  false
  false
  $ cat opaque/$pkg_root/transitive/_install/opaque-recipe
  opaque

The package [other] was *not* built. A native [transitive] runs no recipe:

  $ built() (
  >   cd "$1"
  >   dune trace cat | jq '
  >   select(.cat == "process" and .name == "finish" and .args.target_dirs[]?)
  >   | .args.target_dirs[]' | sort -u
  > )
  $ built native
  "_build/default/.pkg/direct/_install"
  $ built opaque
  "_build/default/.pkg/direct/_install"
  "_build/default/.pkg/transitive/_install"

This pins run-time PATH visibility, unlike the static lookups above, for the
opaque case only. The declared dependencies are not added to $PATH:

  $ cd opaque
  $ env_added "$(cat _build/default/path-output)" "$PATH" | censor
  
  [1]
  $ cd ..

A native [transitive] still installs its binary:

  $ ls native/_build/_private/default/.packages/*/bin
  transitive-bin
