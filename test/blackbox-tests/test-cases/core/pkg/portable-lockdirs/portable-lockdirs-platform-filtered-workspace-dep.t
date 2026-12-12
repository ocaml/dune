A locked package depends on a workspace package whose own dependency is
filtered by platform. Building the locked package must evaluate that filter
for the selected platform, even though a portable lock does not record
platform variables among its saved solver bindings.

  $ mkrepo
  $ add_mock_repo_if_needed

linux-tool provides an executable and is only needed on Linux:

  $ mkpkg linux-tool <<'EOF'
  > install: [
  >   ["mkdir" "-p" "%{bin}%"]
  >   ["sh" "-c" "printf '#!/bin/sh\necho linux-tool ran\n' > %{bin}%/linux-tool"]
  >   ["chmod" "+x" "%{bin}%/linux-tool"]
  > ]
  > EOF

consumer runs linux-tool, which it only reaches through the workspace package
ws:

  $ mkpkg consumer <<'EOF'
  > depends: [ "ws" ]
  > build: [ "linux-tool" ]
  > EOF

  $ write_project() {
  >   cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package (name main) (depends consumer) (allow_empty))
  > (package (name ws) (depends $1) (allow_empty))
  > EOF
  > }
  $ cat > dune <<'EOF'
  > (rule
  >  (alias check)
  >  (deps (package consumer))
  >  (action (progn)))
  > EOF

  $ build_on_linux() {
  >   rm -rf _build
  >   DUNE_CONFIG__OS=linux DUNE_CONFIG__ARCH=x86_64 dune build @check
  > }

A portable lock with the platform-filtered edge:

  $ write_project '(linux-tool (= :os linux))'
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  
  Additionally, some packages will only be built on specific platforms.
  
  arch = arm64; os = linux:
  - linux-tool.0.0.1
  
  arch = x86_64; os = linux:
  - linux-tool.0.0.1

The lock includes linux-tool on Linux, so consumer can run it there:

  $ build_on_linux
  linux-tool ran

A nonportable lock with the platform-filtered edge:

  $ write_project '(linux-tool (= :os linux))'
  $ DUNE_CONFIG__OS=linux DUNE_CONFIG__ARCH=x86_64 \
  > DUNE_CONFIG__PORTABLE_LOCK_DIR=disabled dune pkg lock 2>&1 | head -1
  Solution for dune.lock:
  $ build_on_linux
  linux-tool ran
