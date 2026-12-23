The binaries of locked packages that dune builds itself, from a Dune source,
must be on the PATH given to programs, like those of packages built by their
recipes.

[provider] installs [launcher] and [helper]. It depends on [companion], a
package built by dune installing [cohelper], and on [tool], an opaque package
installing [toolbin] and exporting [TOOL_VAR]. [launcher] runs the others by
name.

  $ mkdir _provider _companion
  $ (cd _companion && make_dune_project_with_package 3.26 companion)
  $ echo '(install (section bin) (files cohelper))' > _companion/dune
  $ printf '#!/bin/sh\necho from cohelper\n' > _companion/cohelper
  $ (cd _provider && make_dune_project_with_package 3.26 provider)
  $ echo '(install (section bin) (files launcher helper))' > _provider/dune
  $ printf '#!/bin/sh\necho from helper\n' > _provider/helper
  $ cat > _provider/launcher <<'EOF'
  > #!/bin/sh
  > for prog in helper cohelper toolbin; do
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
  $ make_lockpkg companion <<EOF
  > (version 0.0.1)
  > (source (copy "$PWD/_companion"))
  > (dune)
  > EOF
  $ make_lockpkg provider <<EOF
  > (version 0.0.1)
  > (source (copy "$PWD/_provider"))
  > (dune)
  > EOF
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
  > (depends companion tool)
  > EOF
  $ make_dune_project 3.26

[dune exec] of a program a locked package installs, from a clean build
directory:

  $ dune exec launcher
  from helper
  from cohelper
  from toolbin
  TOOL_VAR=from-tool

With [--no-build], the program runs with what the previous command built,
which is all of its dependencies:

  $ dune exec --no-build launcher
  from helper
  from cohelper
  from toolbin
  TOOL_VAR=from-tool

Every package directory the context environment puts on PATH exists once the
program is built:

  $ cat > missing.sh <<'EOF'
  > #!/bin/sh
  > echo "$PATH" | tr ':' '\n' | grep -E '/_build/.*/\.(pkg|packages)/' | while read -r dir; do
  >   [ -d "$dir" ] || echo "missing: ${dir#"$PWD"/}"
  > done
  > EOF
  $ chmod +x missing.sh
  $ dune exec ./missing.sh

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

[dune tools env] gives the binaries of the locked packages after
[@pkg-install]:

  $ dune build @pkg-install
  $ (eval "$(dune tools env)" && command -v launcher >/dev/null || echo launcher is missing from PATH)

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

A dependency built by dune is built as a whole: an install entry of it that
is not an executable, and fails to build, fails the build of the dependency,
so the program does not run:

  $ cat >> _companion/dune <<'EOF'
  > (rule (target broken) (action (system "exit 1")))
  > (install (section doc) (files broken))
  > EOF
  $ dune exec launcher 2>&1 | censor | sed -E 's#&& [^ ]+ -c#\&\& $SH -c#'
  Context: _private
  File "dune", line 2, characters 0-49:
  2 | (rule (target broken) (action (system "exit 1")))
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  (cd _build/.sandbox/$DIGEST/default && $SH -c 'exit 1')
  Command exited with code 1.
  [1]

[companion] also installs a [helper]. [provider] depends on [companion], so
its own [helper] shadows that of [companion] on PATH. The workspace no
longer binds [helper]:

  $ echo '(install (section bin) (files cohelper helper))' > _companion/dune
  $ printf '#!/bin/sh\necho from the helper of companion\n' > _companion/helper
  $ chmod +x _companion/helper
  $ rm dune
  $ dune exec launcher
  from helper
  TOOL_VAR=from-tool
  /tool-man in MANPATH: 1
