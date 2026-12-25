%{bin:X} and %{bin-available:X} lookups are narrowed to the packages declared
in the (depends ...) and (depopts ...) fields. Binaries provided by packages
not in the dependency list are not resolved.

  $ make_lockdir

A lockdir package [transitive] that installs [transitive-bin]:

  $ make_lockpkg transitive <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > transitive-bin <<'EOI'
  >           "\| #!/usr/bin/env bash
  >           "\| echo from transitive
  >           "\| EOI
  >   )
  >   (system "chmod +x transitive-bin")
  >   (system "echo 'bin: [ \"transitive-bin\" ]' > transitive.install")
  >  ))
  > EOF

A lockdir package [direct] that depends on [transitive] and installs [direct-bin]:

  $ make_lockpkg direct <<'EOF'
  > (version 0.0.1)
  > (depends transitive)
  > (build
  >  (progn
  >   (system "\| cat > direct-bin <<'EOI'
  >           "\| #!/usr/bin/env bash
  >           "\| echo from direct
  >           "\| EOI
  >   )
  >   (system "chmod +x direct-bin")
  >   (system "echo 'bin: [ \"direct-bin\" ]' > direct.install")
  >  ))
  > EOF

A sibling lockdir package [other] that installs [other-bin], not depended on
by [direct]:

  $ make_lockpkg other <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > other-bin <<'EOI'
  >           "\| #!/usr/bin/env bash
  >           "\| echo from other
  >           "\| EOI
  >   )
  >   (system "chmod +x other-bin")
  >   (system "echo 'bin: [ \"other-bin\" ]' > other.install")
  >  ))
  > EOF

The project's package depends only on [direct] (with a [dir] field so
narrowing kicks in):

  $ make_dune_project 3.26
  $ cat >> dune-project << 'EOF'
  > (package
  >   (allow_empty)
  >   (name my-pkg)
  >   (dir .)
  >   (depends direct))
  > EOF

  $ cat >dune <<'EOF'
  > (rule
  >  (action
  >    (with-stdout-to path-output (bash "echo $PATH"))))
  > (rule
  >  (with-stdout-to direct-out (echo %{bin-available:direct-bin})))
  > (rule
  >  (with-stdout-to transitive-out (echo %{bin-available:transitive-bin})))
  > (rule
  >  (with-stdout-to other-out (echo %{bin-available:other-bin})))
  > EOF

  $ dune build @all

[direct-bin] (direct dep) is available:

  $ cat _build/default/direct-out
  true

[transitive-bin] is not available:

  $ cat _build/default/transitive-out
  false

[other-bin] (package not in the deps closure) is not available:

  $ cat _build/default/other-out
  false

The package [other] was *not* built:

  $ dune trace cat | jq '
  >   select(.cat == "process" and .name == "finish" and .args.target_dirs[]?)
  >   | .args.target_dirs[]' | sort -u
  "_build/default/.pkg/direct/_install"
  "_build/default/.pkg/transitive/_install"

Narrowing shrinks the build-dependency set, not just the visibility and PATH
shown above. Previously, expanding a %{bin:X}/%{bin-available:X} pform forced
the install [cookie] of
every lockdir package through [Artifacts_and_deps.of_closure] (pkg_rules.ml).
Now only [direct]'s closure is forced, so building a single pform-expanding
target no longer pulls in [other], a package outside that closure:

  $ dune clean
  $ dune build direct-out
  $ if test -f "$(get_build_pkg_dir other)/_install/cookie"
  >  then echo "other *was* built"; else echo "other was not built"; fi
  other was not built

[transitive] (in [direct]'s closure) is built too, as it must be:

  $ if test -f "$(get_build_pkg_dir transitive)/_install/cookie"
  >  then echo "transitive *was* built"; else echo "transitive was not built"; fi
  transitive *was* built

Removing this [other] build dependency -- not merely the visibility above -- is
what breaks the in-out cycles: [other] is not built here, while [direct] and
[transitive] (in the closure) still are.

Repeat the lookups in fresh roots with the same [transitive] source built
natively or by an opaque recipe. Install [direct-bin] from an empty file:

  $ mkdir _transitive native
  $ mv dune dune-project dune.lock native/
  $ (cd native && make_lockpkg direct) <<'EOF'
  > (version 0.0.1)
  > (depends transitive)
  > (build
  >  (progn
  >   (system "touch direct-bin")
  >   (system "echo 'bin: [ \"direct-bin\" ]' > direct.install")))
  > EOF
  $ cp -R native opaque
  $ (cd _transitive && make_dune_project_with_package 3.25 transitive)
  $ echo '(install (section bin) (files transitive-bin))' > _transitive/dune
  $ printf '#!/bin/sh\necho from transitive\n' > _transitive/transitive-bin
  $ chmod +x _transitive/transitive-bin
  $ make_backend_lockdirs transitive "$PWD/_transitive"

Each check prints whether [direct-bin] (direct dep), [transitive-bin] and
[other-bin] (package not in the deps closure) are available:

  $ check() (
  >   cd "$1" && dune build @all || exit 1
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
