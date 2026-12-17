`dune rpc list` lists all RPC requests and notifications supported by the
running server along with their supported versions.

  $ # Needed when upgrading this test to Dune language 3.25:
  $ # export DUNE_CONFIG__LANDLOCK=disabled
  $ setup_xdg_runtime_dir
  $ make_simple_rpc_watch_project

  $ start_dune

  $ with_timeout dune rpc list --wait
  Requests:
  - build (1, 2)
  - build_dir (1)
  - dap/build-deps (1)
  - dap/initialize (1)
  - diagnostics (1, 2)
  - dune/rules-plugin/load-rules (1)
  - flush-file-watcher (1)
  - format (1, 2)
  - format-dune-file (1)
  - get-concurrency (1)
  - list-methods (1)
  - pending_promotions (1)
  - ping (1)
  - pkg-enabled (1)
  - poll/diagnostic (1, 2)
  - poll/progress (1, 2, 3)
  - poll/running-jobs (1)
  - promote (1)
  - promote_many (1, 2)
  - runtest (1)
  - server_info (1)
  - set-concurrency (1)
  - simulate-file-watcher-queue-overflow (1)
  - status (1)
  Notifications:
  - cancel-poll/diagnostic (1)
  - cancel-poll/progress (1)
  - cancel-poll/running-jobs (1)
  - notify/abort (1)
  - notify/log (1)
  - shutdown (1)

Non-build RPC commands do not emit a build-forwarding warning when passed common
flags outside Dune:

  $ env -u INSIDE_DUNE dune rpc ping --root .
  Warning:
  Your build request is being forwarded to a running Dune instance. Note that
  certain command line arguments may be ignored.
  Server appears to be responding normally

  $ stop_dune_quiet
