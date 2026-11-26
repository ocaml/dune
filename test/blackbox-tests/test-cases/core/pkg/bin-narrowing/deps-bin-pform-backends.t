A declared lockdir binary shadows an undeclared workspace sibling of the same
name, as in the second section of [deps-bin-pform.t], whichever backend builds
the provider. Beyond that test, the provider is a Dune project, built natively
or by an opaque recipe, and this test checks that the native provider runs no
recipe and that the opaque one really ran its recipe.

Use the same provider and workspace consumers through both backends, in fresh
roots. The workspace sibling is not declared by the consumer, so neither
lookup may select its competing binary.

  $ mkdir -p _provider native opaque
  $ (cd _provider && make_dune_project_with_package 3.25 provider)
  $ echo '(install (section bin) (files (dup.sh as dup)))' > _provider/dune
  $ printf '#!/bin/sh\necho from lockdir\n' > _provider/dup.sh
  $ chmod +x _provider/dup.sh
  $ mkdir -p _selection/sibling _selection/consumer
  $ printf '#!/bin/sh\necho from workspace\n' > _selection/sibling/dup.sh
  $ chmod +x _selection/sibling/dup.sh
  $ cat > _selection/sibling/dune <<'EOF'
  > (install (package sibling) (section bin) (files (dup.sh as dup)))
  > EOF
  $ cat > _selection/consumer/dune <<'EOF'
  > (rule
  >  (action (with-stdout-to via-pform (run %{bin:dup}))))
  > (rule
  >  (deps %{bin:dup})
  >  (action (with-stdout-to via-path (system dup))))
  > EOF
  $ cat > _selection/dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name sibling) (allow_empty) (dir sibling))
  > (package (name consumer) (allow_empty) (dir consumer) (depends provider))
  > EOF
  $ cp -R _selection/. native/
  $ cp -R _selection/. opaque/
  $ make_backend_lockdirs provider "$PWD/_provider"

The native provider is selected without running its failing recipe. Pform
execution and the independent dependency-pform/PATH action both select it.

  $ (cd native && dune build consumer/via-pform consumer/via-path)
  $ cat native/_build/default/consumer/via-pform \
  >   native/_build/default/consumer/via-path
  from lockdir
  from lockdir

The opaque provider gives the same selection result. It is not a workspace
binary to stage in [.binaries]; [(system dup)] finds the installed copy on
[provider]'s PATH. The marker proves that its recipe really ran.

  $ (cd opaque && dune build consumer/via-pform consumer/via-path)
  $ cat opaque/_build/default/consumer/via-pform \
  >   opaque/_build/default/consumer/via-path
  from lockdir
  from lockdir
  $ cat opaque/_build/default/.pkg/provider/_install/opaque-recipe
  opaque
