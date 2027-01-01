A `dynamic-run` action that discovers dependencies dynamically over RPC drops
its Memo dependency edges on a cache miss in watch mode, because
`Action_plugin.Server.build_deps` executes `Memo.run` inside the RPC server
fiber where `Deps_collector` is inactive.

  $ setup_xdg_runtime_dir

  $ cat > dune-project <<'EOF'
  > (lang dune 3.24)
  > (using action-plugin 0.1)
  > EOF

  $ echo v1 > dyn_input
  $ cat > dune <<'EOF'
  > (rule
  >  (target out)
  >  (action
  >   (with-stdout-to out
  >    (dynamic-run action_plugin_helper read dyn_input))))
  > EOF

  $ start_dune
  $ build out
  Success
  $ cat _build/default/out
  v1

Edit the dynamically depended-on file and rebuild in watch mode:

  $ echo v2 > dyn_input
  $ build out
  Success

CR: `_build/default/out` should be rebuilt to `v2`, but stays stale at `v1`:

  $ cat _build/default/out
  v1

  $ stop_dune_quiet
