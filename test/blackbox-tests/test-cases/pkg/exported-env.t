Packages can export environment variables.

Inspect the recipe's final rule as well as its output: a change to a package's
installation path can cause a rebuild without an environment dependency.

  $ export UNRELATED_ENV=present
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (exported_env
  >  (= FOO bar)
  >  (= BAR xxx)
  >  (+= BAR yyy)
  >  (:= BAR zzz))
  > EOF

  $ make_lockpkg middle <<'EOF'
  > (version 1)
  > (depends test)
  > EOF
  $ make_lockpkg usetest <<'EOF'
  > (depends middle)
  > (version 1.2.3)
  > (build
  >  (progn
  >   (system "\| echo FOO=$FOO
  >           "\| echo BAR=$BAR
  >           "\| echo OPAM_PACKAGE_NAME=$OPAM_PACKAGE_NAME
  >           "\| echo OPAM_PACKAGE_VERSION=$OPAM_PACKAGE_VERSION
  >           "\| echo OPAMSWITCH=$OPAMSWITCH
  >   )
  >   (run mkdir -p %{prefix})
  >   (system "echo $FOO/$OPAM_PACKAGE_VERSION > %{prefix}/environment")))
  > EOF

  $ build_pkg usetest
  FOO=bar
  BAR=zzz:yyy:xxx
  OPAM_PACKAGE_NAME=usetest
  OPAM_PACKAGE_VERSION=1.2.3
  OPAMSWITCH=dune
  $ cat "$(get_build_pkg_dir usetest)/target/environment"
  bar/1.2.3

Only test's explicit exports (FOO and BAR) are package metadata. The recipe
also receives standard install paths and the shell environment.

  $ dune rules --format=json "$(get_build_pkg_dir usetest)/target" \
  >   | jq -c '[.[].deps[] | .Env? // empty] | sort'
  ["BAR","FOO"]

Changing FOO rebuilds the installed consumer, so the incremental build agrees
with a fresh one.

  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (exported_env
  >  (= FOO baz)
  >  (= BAR xxx)
  >  (+= BAR yyy)
  >  (:= BAR zzz))
  > EOF
  $ build_pkg usetest > /dev/null 2>&1
  $ target=$(get_build_pkg_dir usetest)/target
  $ cat "$target/environment"
  baz/1.2.3
  $ fresh=_fresh/${target#_build/}
  $ dune build --build-dir _fresh "$fresh" > /dev/null 2>&1
  $ cat "$fresh/environment"
  baz/1.2.3

Changing the package version also invalidates the build.

  $ dune_cmd subst '1[.]2[.]3' '1.2.4' < dune.lock/usetest.pkg > updated.pkg
  $ mv updated.pkg dune.lock/usetest.pkg
  $ build_pkg usetest > /dev/null 2>&1
  $ cat "$(get_build_pkg_dir usetest)/target/environment"
  baz/1.2.4

Workspace rules receive exports both through explicit package dependencies
and through their directory environment. Compare receiving FOO with explicitly
declaring it as an input.

  $ make_dune_project 3.26
  $ cat >dune <<'EOF'
  > (rule
  >  (target workspace-output)
  >  (deps (package test))
  >  (action
  >   (with-stdout-to %{target} (system "echo $FOO"))))
  > (rule
  >  (target implicit-output)
  >  (action
  >   (with-stdout-to %{target} (system "echo $FOO"))))
  > (rule
  >  (target declared-env-output)
  >  (deps (env_var FOO))
  >  (action
  >   (with-stdout-to %{target} (system "echo $FOO"))))
  > EOF
  $ dune build workspace-output implicit-output declared-env-output
  $ cat _build/default/workspace-output _build/default/implicit-output
  baz
  baz

Only the packages' explicit exports are tracked, not the variables derived
from their install layout.

  $ dune rules --format=json workspace-output \
  >   | jq -c '[.[].deps[] | .Env? // empty] | sort'
  ["BAR","FOO"]
  $ dune rules --format=json implicit-output \
  >   | jq -c '[.[].deps[] | .Env? // empty] | sort'
  ["BAR","FOO"]

Changing FOO rebuilds both rules in the same build directory.

  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (exported_env
  >  (= FOO qux)
  >  (= BAR xxx)
  >  (+= BAR yyy)
  >  (:= BAR zzz))
  > EOF
  $ dune build workspace-output implicit-output
  $ cat _build/default/workspace-output _build/default/implicit-output
  qux
  qux

An explicit declaration distinguishes a present environment dependency
from an absent one.

  $ dune rules --format=json declared-env-output |
  >   jq -c '.[] | .deps | { declared: (index({Env: "FOO"}) != null),
  >                         absent: (index({Env: "MISSING"}) != null),
  >                         ambient: (index({Env: "UNRELATED_ENV"}) != null) }'
  {"declared":true,"absent":false,"ambient":false}

Host and target contexts can supply package exports from different lockdirs.
Use a separate project with an empty package: no binary lookup is involved.

  $ mkdir cross-context
  $ cd cross-context
  $ make_dune_project 3.26
  $ cat >>dune-project <<'EOF'
  > (package (name consumer) (allow_empty) (dir .) (depends provider))
  > EOF
  $ make_lockdir
  $ make_lockpkg provider <<'EOF'
  > (version 0.0.1)
  > EOF
  $ cp -R dune.lock host.lock
  $ cp -R dune.lock target.lock
  $ cat >>host.lock/provider.pkg <<'EOF'
  > (exported_env
  >  (= HOST_ONLY host)
  >  (+= PATH host-export))
  > EOF
  $ cat >>target.lock/provider.pkg <<'EOF'
  > (exported_env (= TARGET_ONLY target))
  > EOF
  $ cat >dune-workspace <<'EOF'
  > (lang dune 3.25)
  > (pkg enabled)
  > (lock_dir (path dune.lock))
  > (lock_dir (path host.lock))
  > (lock_dir (path target.lock))
  > (context (default))
  > (context (default (name host) (lock_dir host.lock)))
  > (context (default (name target) (host host) (lock_dir target.lock)))
  > EOF
  $ cat >dune <<'EOF'
  > (rule
  >  (enabled_if (= %{context_name} target))
  >  (target exports)
  >  (deps (package provider))
  >  (action
  >   (with-stdout-to %{target}
  >    (system "\| echo $HOST_ONLY/$TARGET_ONLY
  >            "\| case $PATH in
  >            "\|   *host-export*) echo host-path ;;
  >            "\|   *) echo missing-host-path ;;
  >            "\| esac
  >    ))))
  > EOF
  $ dune build _build/target/exports
  $ cat _build/target/exports
  host/target
  host-path

The action receives all three exports, but declares no environment reads.
PATH here includes an explicit host export, not just installation paths.

  $ dune rules --format=json _build/target/exports |
  >   jq -c '[.[].deps[] | .Env? // empty] | sort'
  ["HOST_ONLY","PATH","TARGET_ONLY"]

Changing the host's export rebuilds the target rule.

  $ dune_cmd subst 'HOST_ONLY host' 'HOST_ONLY changed' < host.lock/provider.pkg > updated.pkg
  $ mv updated.pkg host.lock/provider.pkg
  $ dune build _build/target/exports
  $ cat _build/target/exports
  changed/target
  host-path

A later host export can clear a merged binding on Windows. Explicit package
dependencies still supply their selected exports.

  $ cat >host.lock/suppressor.pkg <<'EOF'
  > (version 0.0.1)
  > (depends provider)
  > (exported_env (= HOST_ONLY "") (= PATH ""))
  > EOF
  $ dune build _build/target/exports
  $ cat _build/target/exports
  changed/target
  host-path
  $ dune rules --format=json _build/target/exports |
  >   jq -c '[.[].deps[] | .Env? // empty] | sort'
  ["HOST_ONLY","PATH","TARGET_ONLY"]

An action only gets the PATH of the packages it depends on. The suppressor
clears the host's PATH, so neither the implicit action nor an explicit
dependency on the suppressor tracks the inherited PATH.

  $ make_dune_project 3.26
  $ rm target.lock/provider.pkg
  $ cat >dune <<'EOF'
  > (rule
  >  (action (with-stdout-to implicit-path
  >   (system "case $PATH in *host-export*) echo host ;; *) echo ambient ;; esac"))))
  > (rule
  >  (deps (package suppressor))
  >  (action (with-stdout-to explicit-path (system "echo $PATH"))))
  > EOF
  $ PATH="$PWD/ambient-bin:$PATH" dune build _build/target/explicit-path \
  >   _build/target/implicit-path
  $ grep -qF "$PWD/ambient-bin" _build/target/explicit-path
  $ cat _build/target/implicit-path
  ambient
  $ dune rules --format=json _build/target/implicit-path |
  >   jq '.[] | .deps | index({Env: "PATH"}) != null'
  false
  $ dune rules --format=json _build/target/explicit-path |
  >   jq '.[] | .deps | index({Env: "PATH"}) != null'
  false

Removing the suppressor does not add host package bins to the implicit
action's PATH, so it still sees the ambient PATH and tracks nothing.

  $ rm host.lock/suppressor.pkg
  $ dune build _build/target/implicit-path
  $ cat _build/target/implicit-path
  ambient
  $ dune rules --format=json _build/target/implicit-path |
  >   jq '.[] | .deps | index({Env: "PATH"}) != null'
  false

Moving the same package to the target changes nothing for the implicit action.

  $ mv host.lock/provider.pkg target.lock/
  $ dune build _build/target/implicit-path
  $ cat _build/target/implicit-path
  ambient
  $ dune rules --format=json _build/target/implicit-path |
  >   jq '.[] | .deps | index({Env: "PATH"}) != null'
  false

An opam switch's generated toolchain context uses the ambient FOO, not the
export from dune.lock.

  $ cd ..
  $ mkdir mock-bin
  $ cat >mock-bin/opam <<'EOF'
  > #!/bin/sh
  > case "$1" in
  >   --version) echo 2.3.0 ;;
  >   config) echo '((OPAM_SWITCH_PREFIX "/switch"))' ;;
  >   *) exit 1 ;;
  > esac
  > EOF
  $ chmod +x mock-bin/opam
  $ export PATH="$PWD/mock-bin:$PATH" FOO=ambient
  $ cat >dune-workspace <<'EOF'
  > (lang dune 3.25)
  > (context (default))
  > (context (opam (name sw) (switch mock) (targets tc)))
  > EOF
  $ dune build _build/sw.tc/implicit-output
  $ cat _build/sw.tc/implicit-output
  ambient
  $ dune rules --format=json _build/sw.tc/implicit-output |
  >   jq -c '[.[].deps[] | .Env? // empty] | sort'
  []

Conversely, an explicitly selected lock context injects FOO even when package
management is disabled. The rule does not declare an environment read.

  $ cat >dune-workspace <<'EOF'
  > (lang dune 3.25)
  > (pkg disabled)
  > (context (default (lock_dir dune.lock)))
  > EOF
  $ dune build implicit-output
  $ cat _build/default/implicit-output
  qux
  $ dune rules --format=json implicit-output |
  >   jq -c '[.[].deps[] | .Env? // empty] | sort'
  ["BAR","FOO"]
