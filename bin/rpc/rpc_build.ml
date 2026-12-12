open Import

let term =
  (* CR-someday Alizter: document this option *)
  let name_ = Arg.info [] ~docv:"TARGET" ~doc:None in
  let+ (builder : Common.Builder.t) = Common.Builder.term
  and+ wait = Rpc_common.wait_term
  and+ format = Rpc_common.Output_format.term
  and+ targets = Arg.(value & pos_all string [] name_) in
  let common, config =
    builder
    |> Common.Builder.forbid_builds
    |> Common.Builder.disable_log_file
    |> Common.init
  in
  Scheduler_setup.go_with_rpc_server ~common ~config
  @@ fun () ->
  let open Fiber.O in
  let+ response =
    Rpc_common.fire_request_with_progress
      ~name:"build"
      ~wait
      ~config
      builder
      Dune_rpc.Procedures.Public.build
      targets
  in
  match format, response with
  | Text, Success -> print_endline "Success"
  | Text, Failure _ ->
    print_endline "Failure";
    raise Dune_util.Report_error.Already_reported
  | Json, Success ->
    print_endline (Json.to_string (Rpc_common.json_of_build_outcome response))
  | Json, Failure _ ->
    print_endline (Json.to_string (Rpc_common.json_of_build_outcome response));
    raise Dune_util.Report_error.Already_reported
;;

let info =
  let doc =
    "build a given target (requires dune to be running in passive watching mode)"
  in
  Cmd.info "build" ~doc
;;

let cmd = Cmd.v info term
