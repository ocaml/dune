A locked package depends on a workspace package whose own dependency is
filtered by platform. Building the locked package must evaluate that filter
for the selected platform, even though a portable lock does not record
platform variables among its saved solver bindings.

  $ add_mock_repo_if_needed

linux-tool provides an executable and is only needed on Linux:

  $ make_mock_dev_tool_package linux-tool linux-tool "linux-tool ran"

consumer runs linux-tool, which it only reaches through the workspace package
ws:

  $ mkpkg consumer <<'EOF'
  > depends: [ "ws" ]
  > build: [ "linux-tool" ]
  > EOF

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name main) (depends consumer) (allow_empty))
  > (package (name ws) (depends (linux-tool (= :os linux))) (allow_empty))
  > EOF
  $ cat > dune <<'EOF'
  > (rule
  >  (alias check)
  >  (deps (package consumer))
  >  (action (progn)))
  > EOF

A portable lock with the platform-filtered edge:

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  
  Additionally, some packages will only be built on specific platforms.
  
  arch = arm64; os = linux
  arch = x86_64; os = linux:
  - linux-tool.0.0.1

The lock includes linux-tool on Linux, so consumer can run it there:

  $ rm -rf _build
  $ dune build @check
  linux-tool ran

A nonportable lock with the platform-filtered edge:

  $ DUNE_CONFIG__PORTABLE_LOCK_DIR=disabled dune pkg lock 2>&1 | head -1
  Solution for dune.lock:
  $ rm -rf _build
  $ dune build @check
  linux-tool ran
