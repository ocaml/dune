In passive watch mode, builds are requested over RPC, so targets given on the
command line are rejected instead of being ignored. See #7761.

  $ make_dune_project 3.0

  $ dune build --passive-watch-mode @check
  Error: Targets cannot be given in passive watch mode.
  Hint: Request builds with an RPC client, such as dune rpc build.
  [1]

  $ dune build --passive-watch-mode --alias check
  Error: Targets cannot be given in passive watch mode.
  Hint: Request builds with an RPC client, such as dune rpc build.
  [1]
