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
