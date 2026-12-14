The monitor offers @install, but sends it unchanged to the real watch server.
The server interprets this as a file, unlike the build CLI's alias syntax.
Use a generated installed file so success cannot mean an empty alias did nothing.

  $ make_dune_project_with_package 3.25 repro
  $ cat > dune <<'EOF'
  > (rule
  >  (target payload)
  >  (deps source)
  >  (action (with-stdout-to %{target} (cat source))))
  > (install
  >  (section share)
  >  (files payload))
  > EOF
  $ echo 'install action ran' > source

An ordinary CLI build succeeds and produces the installed artifact in its own
build directory, without priming the watch server's build directory.

  $ dune build --build-dir _cli_build @install
  $ cat _cli_build/install/default/share/repro/payload
  install action ran
  $ test ! -e _build/default/payload

Drive the actual monitor in a terminal, selecting its @install preset with Up.
Its RPC client connects to a real passive watch server, not a mock responder.

  $ start_dune
  $ ./pty_driver.exe build-install-selected
  initial terminal mode is raw: true
  monitor offers @install: true
  Build failed (1 error(s)): @install.
  monitor exit status: 0
  $ dune diagnostics
  Error: Don't know how to build @install
  $ test ! -e _build/default/payload
  $ stop_dune_quiet

Typing @install instead of selecting the preset takes the same failing path.
Restart the passive server to start with its initial progress state again.

  $ start_dune
  $ ./pty_driver.exe build-install-typed
  initial terminal mode is raw: true
  monitor offers @install: true
  Build failed (1 error(s)): @install.
  monitor exit status: 0
  $ dune diagnostics
  Error: Don't know how to build @install
  $ test ! -e _build/default/payload

The CLI also succeeds when forwarding to that same watch server. The installed
file proves this is an actual successful build, not merely an accepted request.

  $ dune build @install
  Success
  $ cat _build/install/default/share/repro/payload
  install action ran
  $ dune diagnostics
  $ stop_dune_quiet

Distinguish nonrecursive, directory-qualified and recursive aliases using
observable actions at the root, in a child and grandchild, and in a sibling.
Currently all shorthand forms fail before running those actions.

  $ mkdir -p scopes/child/grandchild scopes/sibling
  $ cd scopes
  $ make_dune_project 3.25
  $ for dir in . child child/grandchild sibling; do
  >   cat > "$dir/dune" <<'EOF'
  > (rule
  >  (alias probe)
  >  (target probe-stamp)
  >  (action (write-file %{target} "alias action ran")))
  > EOF
  > done
  $ cat >> dune <<'EOF'
  > (rule
  >  (target plain)
  >  (action (write-file %{target} "plain action ran")))
  > EOF
  $ monitor_build () {
  >   start_dune
  >   ../pty_driver.exe build-target "$1"
  >   dune diagnostics
  >   stop_dune_quiet
  > }
  $ stamps () {
  >   find _build/default -name probe-stamp -type f | sort
  > }

A nonrecursive alias must run only the root action.

  $ monitor_build @@probe
  initial terminal mode is raw: true
  monitor offers @install: true
  Build failed (1 error(s)): @@probe.
  monitor exit status: 0
  Error: Don't know how to build @@probe
  $ stamps

A directory-qualified recursive alias must include its grandchild, but not its
sibling. These paths remain workspace-root-relative.

  $ monitor_build @child/probe
  initial terminal mode is raw: true
  monitor offers @install: true
  Build failed (1 error(s)): @child/probe.
  monitor exit status: 0
  Error: Don't know how to build @child/probe
  $ stamps

A recursive alias at the root must include the sibling as well.

  $ monitor_build @probe
  initial terminal mode is raw: true
  monitor offers @install: true
  Build failed (1 error(s)): @probe.
  monitor exit status: 0
  Error: Don't know how to build @probe
  $ stamps

Ordinary files already work, and genuinely unknown targets must still fail.

  $ monitor_build plain
  initial terminal mode is raw: true
  monitor offers @install: true
  Build succeeded: plain.
  monitor exit status: 0
  $ cat _build/default/plain
  plain action ran
  $ monitor_build missing-target
  initial terminal mode is raw: true
  monitor offers @install: true
  Build failed (1 error(s)): missing-target.
  monitor exit status: 0
  Error: Don't know how to build missing-target

Raw RPC arguments keep their dependency-expression contract: @probe is a file,
whereas (alias probe) is a nonrecursive alias.

  $ start_dune
  $ dune rpc build --wait @probe
  Failure
  [1]
  $ dune diagnostics
  Error: Don't know how to build @probe
  $ dune rpc build --wait '(alias probe)'
  Success
  $ cat _build/default/probe-stamp
  alias action ran
  $ stop_dune_quiet
