Rule plugins that support no common version of the load-rules RPC method.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ mkdir plugin a b c
  $ cat > plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rpc dune-rpc-lwt dune-rules-plugin lwt lwt.unix))
  > (plugin
  >  (name generate)
  >  (executable ./rules.exe))
  > EOF

The plugin connects and initializes as usual, but offers only version 0 of the
method, which Dune has never supported.

  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rpc_lwt.V1
  > module Chan = struct
  >   type t = Lwt_io.input_channel * Lwt_io.output_channel
  > end
  > module Client = struct
  >   include Private.Client
  >   let set_version_0 = function
  >     | Handle_request _ ->
  >       let module Rpc = Dune_rpc.Private in
  >       let spec =
  >         Rpc.Decl.Spec.Request.create
  >           ~method_:(Rpc.Method.Name.of_string "dune/rules-plugin/load-rules")
  >           ~version:0
  >           ~req:Rpc.Id.sexp
  >           ~resp:Rpc.Id.sexp
  >       in
  >       Handle_request
  >         ( Rpc.Decl.Callee.Request.singleton spec
  >         , fun _ -> failwith "unexpected request" )
  >     | proc -> proc
  >   let connect_with_menu ?handler ~private_menu =
  >     connect_with_menu
  >       ?handler ~private_menu:(List.map set_version_0 private_menu)
  > end
  > module Plugin = Dune_rules_plugin.Make (Private.Fiber) (Chan) (Client)
  > let () =
  >   Lwt_main.run
  >     (let open Lwt.Syntax in
  >      let* where = Where.get ~env:Sys.getenv_opt ~build_dir:"_build" in
  >      let where = Option.get (Result.get_ok where) in
  >      let* chan = connect_chan where in
  >      Plugin.run chan ~f:(fun _ -> failwith "unexpected request"))
  > EOF
  $ dune build plugin/rules.exe
  $ export DUNE_TRACE=action
  $ build_dirs () {
  >   with_timeout dune build "$@" > .#dune-output 2>&1
  > }
  $ plugin_events () {
  >   trace_jq '
  >     [ .[] | select(.name | startswith("rule-plugin-")) ]
  >     | group_by(.name)[]
  >     | "\(.[0].name) \(length)"'
  > }

A protocol version mismatch is reported as a user error located at the
invocation.

  $ echo '(plugin.generate)' > a/dune
  $ build_dirs a
  [1]
  $ cat .#dune-output
  File "a/dune", line 1, characters 0-17:
  1 | (plugin.generate)
      ^^^^^^^^^^^^^^^^^
  Error: Rule plugin "generate" does not support a compatible version of the
  rule plugin protocol.
  Hint: Rebuild the plugin against this version of Dune.

Dune exits cleanly instead of hanging, and the plugin exits with it.

  $ plugin_events
  rule-plugin-connected 1
  rule-plugin-disconnected 1
  rule-plugin-exited 1
  rule-plugin-spawn 1
  $ PLUGIN_PID=$(trace_jq '
  >   .[] | select(.name == "rule-plugin-spawn") | .args.pid')
  $ kill -0 "$PLUGIN_PID" 2>/dev/null
  [1]

The first failing invocation stops the evaluation of its dune file, so several
invocations in one directory give a single error.

  $ printf '(plugin.generate)\n(plugin.generate)\n' > a/dune
  $ build_dirs a
  [1]
  $ grep -c 'does not support a compatible version' .#dune-output
  1

The error is repeated for every directory that invokes the plugin, although they
all share one plugin process.

  $ for dir in a b c; do echo '(plugin.generate)' > $dir/dune; done
  $ build_dirs a b c
  [1]
  $ grep -c 'does not support a compatible version' .#dune-output
  3
  $ grep -o 'File "[^"]*"' .#dune-output | sort
  File "a/dune"
  File "b/dune"
  File "c/dune"
  $ plugin_events
  rule-plugin-connected 1
  rule-plugin-disconnected 1
  rule-plugin-exited 1
  rule-plugin-spawn 1
