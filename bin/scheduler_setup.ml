open Import
open Scheduler

let scheduler_config dune_config ~watch_exclusions =
  let config =
    Dune_config.for_scheduler dune_config ~print_ctrl_c_warning:true ~watch_exclusions
  in
  Clflags.concurrency := config.concurrency;
  config
;;

let no_build_no_rpc ~config:dune_config f =
  let config = scheduler_config dune_config ~watch_exclusions:[] in
  Run.go config f
;;

let go_without_rpc_server ~(common : Common.t) ~config:dune_config f =
  let watch_exclusions = Common.watch_exclusions common in
  let config = scheduler_config dune_config ~watch_exclusions in
  Run.go config f
;;

let await_action_runner common =
  match Common.action_runner common with
  | None -> Fiber.return ()
  | Some action_runner -> Dune_engine.Action_runner.ensure_ready action_runner
;;

let run_with_rpc_server server f =
  let open Fiber.O in
  let* server = server in
  Fiber.fork_and_join_unit
    (fun () -> Dune_rpc_impl.Server.run server)
    (fun () -> Fiber.finalize f ~finally:(fun () -> Dune_rpc_impl.Server.stop server))
;;

let run_with_rule_plugins f =
  Fiber.fork_and_join_unit Dune_rules.Rule_plugin_runner.run (fun () ->
    Fiber.finalize f ~finally:Dune_rules.Rule_plugin_runner.stop)
;;

let go_with_rpc_server ~common ~config f =
  let f () = run_with_rule_plugins f in
  let f =
    match Common.rpc common with
    | `Allow server ->
      fun () ->
        run_with_rpc_server server (fun () ->
          let open Fiber.O in
          let* () = await_action_runner common in
          f ())
    | `Forbid_builds -> f
  in
  go_without_rpc_server ~common ~config f
;;

let go_with_rpc_server_and_file_watcher ~(common : Common.t) ~config:dune_config run =
  let watch_exclusions = Common.watch_exclusions common in
  let config = scheduler_config dune_config ~watch_exclusions in
  let file_watcher = Common.file_watcher common in
  let run_with_rpc () =
    match Common.rpc common with
    | `Allow server ->
      run_with_rpc_server server (fun () ->
        let open Fiber.O in
        let* () = await_action_runner common in
        run ())
    | `Forbid_builds -> run ()
  in
  Run.go config ~file_watcher (fun () -> run_with_rule_plugins run_with_rpc)
;;
