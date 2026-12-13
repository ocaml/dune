The monitor should build @install just like the CLI.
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
  Build succeeded: @install.
  monitor exit status: 0
  $ dune diagnostics
  $ cat _build/install/default/share/repro/payload
  install action ran
  $ stop_dune_quiet

Change the source so typing @install must rebuild the installed file.
Restart the passive server to start with its initial progress state again.

  $ echo 'typed install' > source
  $ start_dune
  $ ./pty_driver.exe build-install-typed
  initial terminal mode is raw: true
  monitor offers @install: true
  Build succeeded: @install.
  monitor exit status: 0
  $ dune diagnostics
  $ cat _build/install/default/share/repro/payload
  typed install

The CLI also succeeds when forwarding to that same watch server.

  $ echo 'install action ran' > source
  $ dune build @install
  Success
  $ cat _build/install/default/share/repro/payload
  install action ran
  $ dune diagnostics
  $ stop_dune_quiet

Distinguish nonrecursive, directory-qualified and recursive aliases using
observable actions at the root, in a child and grandchild, and in a sibling.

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
  Build succeeded: @@probe.
  monitor exit status: 0
  $ stamps
  _build/default/probe-stamp

A directory-qualified recursive alias must include its grandchild, but not its
sibling. These paths remain workspace-root-relative.

  $ monitor_build @child/probe
  initial terminal mode is raw: true
  monitor offers @install: true
  Build succeeded: @child/probe.
  monitor exit status: 0
  $ stamps
  _build/default/child/grandchild/probe-stamp
  _build/default/child/probe-stamp
  _build/default/probe-stamp

A recursive alias at the root must include the sibling as well.

  $ monitor_build @probe
  initial terminal mode is raw: true
  monitor offers @install: true
  Build succeeded: @probe.
  monitor exit status: 0
  $ stamps
  _build/default/child/grandchild/probe-stamp
  _build/default/child/probe-stamp
  _build/default/probe-stamp
  _build/default/sibling/probe-stamp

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

  $ mv _build _monitor_build
  $ start_dune
  $ dune rpc build --wait @probe
  Failure
  [1]
  $ dune diagnostics
  Error: Don't know how to build @probe
  $ test ! -e _build/default/probe-stamp
  $ dune rpc build --wait '(alias probe)'
  Success
  $ cat _build/default/probe-stamp
  alias action ran
  $ stop_dune_quiet
