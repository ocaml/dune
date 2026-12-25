The binaries of locked packages that dune builds itself, from a Dune source,
must be on the PATH given to programs, like those of packages built by their
recipes.

[provider] installs [launcher] and [helper]. It depends on [companion], a
native package installing [cohelper], on [tool], an opaque package installing
[toolbin] and exporting [TOOL_VAR], and on [wsp], a workspace package
installing [wshelper]. [launcher] runs the others by name.

  $ mkdir _provider _companion
  $ (cd _companion && make_dune_project_with_package 3.26 companion)
  $ echo '(install (section bin) (files cohelper))' > _companion/dune
  $ printf '#!/bin/sh\necho from cohelper\n' > _companion/cohelper
  $ (cd _provider && make_dune_project_with_package 3.26 provider)
  $ echo '(install (section bin) (files launcher helper))' > _provider/dune
  $ printf '#!/bin/sh\necho from helper\n' > _provider/helper
  $ cat > _provider/launcher <<'EOF'
  > #!/bin/sh
  > for prog in helper cohelper toolbin wshelper; do
  >   if command -v $prog >/dev/null; then
  >     $prog
  >   else
  >     echo $prog is missing from PATH
  >   fi
  > done
  > echo "TOOL_VAR=${TOOL_VAR-unset}"
  > EOF
  $ chmod +x _companion/cohelper _provider/helper _provider/launcher

  $ make_lockdir
  $ make_dune_source_lockpkg native companion "$PWD/_companion"
  $ make_dune_source_lockpkg native provider "$PWD/_provider"
  $ make_lockpkg tool <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| printf '#!/bin/sh\necho from toolbin\n' > toolbin;
  >          "\| chmod +x toolbin;
  >          "\| echo 'bin: [ "toolbin" ]' > tool.install
  >  ))
  > (exported_env (= TOOL_VAR from-tool))
  > EOF
  $ append_to_lockpkg provider <<EOF
  > (depends companion tool wsp)
  > EOF
  $ make_dune_project 3.26
  $ echo '(package (name wsp) (allow_empty))' >> dune-project
  $ echo '(install (section bin) (files wshelper))' > dune
  $ printf '#!/bin/sh\necho from wshelper\n' > wshelper
  $ chmod +x wshelper

[dune exec] of a program a locked package installs, from a clean build
directory:

  $ dune exec launcher
  from helper
  from cohelper
  from toolbin
  from wshelper
  TOOL_VAR=from-tool

Nothing is built with [--no-build], the install layout of the program's
package included:

  $ dune exec --no-build launcher
  helper is missing from PATH
  cohelper is missing from PATH
  from toolbin
  wshelper is missing from PATH
  TOOL_VAR=from-tool

Known gap: the context environment lists an [_install/bin] entry for every
locked package. A natively built package never has one, and nothing builds
that of an opaque package, so these entries are missing even once the
program is built:

  $ cat > missing.sh <<'EOF'
  > #!/bin/sh
  > echo "$PATH" | tr ':' '\n' | grep -E '/_build/.*/\.(pkg|packages)/' | while read -r dir; do
  >   [ -d "$dir" ] || echo "missing: ${dir#"$PWD"/}"
  > done
  > EOF
  $ chmod +x missing.sh
  $ dune exec ./missing.sh
  missing: _build/default/.pkg/provider/_install/bin
  missing: _build/default/.pkg/companion/_install/bin

A program of the workspace runs in the environment of the workspace, without
the install layout of any package:

  $ cat > layout.sh <<'EOF'
  > #!/bin/sh
  > echo "$PATH" | tr ':' '\n' | grep "^$PWD/_build/.*/\.packages/"
  > echo "TOOL_VAR=${TOOL_VAR-unset}"
  > EOF
  $ chmod +x layout.sh
  $ dune exec ./layout.sh
  TOOL_VAR=from-tool

Known gap: [dune tools env] names the same [_install/bin] entries, so it
does not give the binaries of natively built packages, even after
[@pkg-install]:

  $ dune build @pkg-install
  $ (eval "$(dune tools env)" && command -v launcher >/dev/null || echo launcher is missing from PATH)
  launcher is missing from PATH

Only PATH gains the binaries of the program's package and its dependencies;
the rest of the environment is that of the directory. [tool] adds to
[MANPATH], and the workspace overrides [TOOL_VAR] and binds [helper]
explicitly, which, once built, takes precedence over the [helper] of
[provider]:

  $ make_lockpkg tool <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| printf '#!/bin/sh\necho from toolbin\n' > toolbin;
  >          "\| chmod +x toolbin;
  >          "\| echo 'bin: [ "toolbin" ]' > tool.install
  >  ))
  > (exported_env (= TOOL_VAR from-tool) (+= MANPATH /tool-man))
  > EOF
  $ cat > dune <<'EOF'
  > (install (section bin) (files wshelper))
  > (env
  >  (_
  >   (env-vars (TOOL_VAR from-workspace))
  >   (binaries (bound-helper as helper))))
  > EOF
  $ printf '#!/bin/sh\necho from the bound helper\n' > bound-helper
  $ chmod +x bound-helper
  $ cat > _provider/launcher <<'EOF'
  > #!/bin/sh
  > helper
  > echo "TOOL_VAR=${TOOL_VAR-unset}"
  > echo "/tool-man in MANPATH: $(echo "$MANPATH" | tr ':' '\n' | grep -cx /tool-man)"
  > EOF
  $ dune build .bin/helper
  $ dune exec launcher
  from the bound helper
  TOOL_VAR=from-workspace
  /tool-man in MANPATH: 1

An install entry of a dependency that is not an executable is not needed to
run the program, and failing to build it does not stop the program:

  $ cat >> _companion/dune <<'EOF'
  > (rule (target broken) (action (system "exit 1")))
  > (install (section doc) (files broken))
  > EOF
  $ dune exec launcher
  from the bound helper
  TOOL_VAR=from-workspace
  /tool-man in MANPATH: 1

[companion] also installs a [helper]. [provider] depends on [companion], so
its own [helper] shadows that of [companion], as it would on PATH. The
workspace no longer binds [helper]:

  $ echo '(install (section bin) (files cohelper helper))' > _companion/dune
  $ printf '#!/bin/sh\necho from the helper of companion\n' > _companion/helper
  $ chmod +x _companion/helper
  $ echo '(install (section bin) (files wshelper))' > dune
  $ dune exec launcher
  from helper
  TOOL_VAR=from-tool
  /tool-man in MANPATH: 1
