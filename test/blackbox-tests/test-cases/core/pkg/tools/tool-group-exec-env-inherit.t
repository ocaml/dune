A tool in an inheriting group that needs the environment of its packages
when it runs.

bar and baz each set a variable, and envtool prints both:

  $ mkrepo
  $ mkpkg bar <<EOF
  > setenv: [ [ SHARED_VAR = "from bar" ] ]
  > EOF
  $ mkpkg baz <<EOF
  > setenv: [ [ OWN_VAR = "from baz" ] ]
  > EOF
  $ mkpkg envtool <<'EOF'
  > depends: [ "bar" "baz" ]
  > install: [
  >   [ "mkdir" "-p" "%{bin}%" ]
  >   [ "sh" "-c" "printf '#!/bin/sh\necho shared=$SHARED_VAR\necho own=$OWN_VAR\n' > %{bin}%/envtool" ]
  >   [ "chmod" "+x" "%{bin}%/envtool" ]
  > ]
  > EOF

The project depends on bar, so the group shares it; baz belongs to the group
alone:

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools envtool)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1

  $ dune tools install envtool
  Solution for _build/.dev-tools.locks/envtool:
  - bar.0.0.1
  - baz.0.0.1
  - envtool.0.0.1


Through "dune tools env", envtool is found but the variables are missing,
because only PATH is exported:

  $ dune build _build/_private/default/.dev-tool/envtool/envtool/target
  $ (eval $(dune tools env) && envtool)
  shared=
  own=

"dune exec" runs envtool with the variables of both packages:

  $ dune exec envtool
  shared=from bar
  own=from baz

When both packages set the same variable, the one declared last should win,
whether or not it is shared. ordertool depends on bar then on baz:

  $ mkpkg bar <<EOF
  > setenv: [ [ ORDER_VAR = "from bar" ] ]
  > EOF
  $ mkpkg baz <<EOF
  > setenv: [ [ ORDER_VAR = "from baz" ] ]
  > EOF
  $ mkpkg ordertool <<'EOF'
  > depends: [ "bar" "baz" ]
  > install: [
  >   [ "mkdir" "-p" "%{bin}%" ]
  >   [ "sh" "-c" "printf '#!/bin/sh\necho order=$ORDER_VAR\n' > %{bin}%/ordertool" ]
  >   [ "chmod" "+x" "%{bin}%/ordertool" ]
  > ]
  > EOF
  $ sed 's/(tools envtool)/(tools ordertool)/' dune-workspace > dune-workspace.new
  $ mv dune-workspace.new dune-workspace
  $ dune pkg lock > /dev/null 2>&1
  $ dune tools install ordertool
  Solution for _build/.dev-tools.locks/ordertool:
  - bar.0.0.1
  - baz.0.0.1
  - ordertool.0.0.1
  $ dune exec ordertool
  order=from baz
