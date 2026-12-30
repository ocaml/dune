Installing a tool group while dune runs in watch mode, on macOS.

`dune tools install` locks the group itself, then has the running dune build
it. That dune must fetch the sources of the freshly locked packages.

Packages are fetched from git, so they go through the _fetch context:

  $ mkrepo
  $ mkgitpkg() {
  > mkdir -p _src/$1
  > printf '#!/bin/sh\necho hello from %s\n' $1 > _src/$1/$1
  > chmod a+x _src/$1/$1
  > git -C _src/$1 init --quiet
  > git -C _src/$1 add -A
  > git -C _src/$1 commit --quiet -m init
  > mkpkg $1 <<EOF
  > url { src: "git+file://$PWD/_src/$1" }
  > install: [ "cp" "$1" "%{bin}%/$1" ]
  > EOF
  > }
  $ mkgitpkg dep
  $ mkgitpkg foo

The project depends on dep, and the workspace declares a tool group with foo:

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package (name proj) (allow_empty) (depends dep))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (lock_dir (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools foo)
  >  (lock_dir (repositories mock)))
  > EOF

Start dune in watch mode and build the project dependencies, so that it
generates the _fetch rules, before the group is locked:

  $ start_dune
  $ dune build @pkg-install
  Success

Install the group.

BUG: the running dune does not see the tool lock dir appear, because the
watcher drops the events of paths in the build directory, so it fails to build
foo:

  $ dune tools install foo 2>&1 | grep -E '^(Solution|-|Error)' | sed -E 's/url-[0-9a-f]+/url-$DIGEST/'
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1
  Error: No rule found for url-$DIGEST-dir (context
  -> required by _build/_private/default/.dev-tool/foo/foo/source
  -> required by _build/_private/default/.dev-tool/foo/foo/target
  Error: Build failed with 1 error.
  [1]
  $ (eval $(dune tools env) && foo) 2>&1 | dune_cmd subst '.*line [0-9]*: ' ''
  foo: command not found
  [127]

The running dune prints its build summary after answering the build request:
wait for both summaries before stopping it.

  $ wait_for_watch_build_summary 2
  $ stop_dune | grep -E '^(Success|Error|Had)' | sed -E 's/url-[0-9a-f]+/url-$DIGEST/'
  Success, waiting for filesystem changes...
  Error: No rule found for url-$DIGEST-dir (context
  Had 1 error, waiting for filesystem changes...
