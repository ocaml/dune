open Import

let info =
  let doc = "Fetch and return errors from the current build." in
  Cmd.info "diagnostics" ~doc
;;

let term =
  let+ (builder : Common.Builder.t) = Common.Builder.term
  and+ format = Rpc.Rpc_common.Output_format.term in
  Rpc.Rpc_common.client_term builder (fun () ->
    let open Fiber.O in
    let+ errors =
      Rpc.Rpc_common.fire_request
        ~name:"diagnostics_cmd"
        ~wait:false
        builder
        Dune_rpc.Procedures.Public.diagnostics
        ()
    in
    match format with
    | Text ->
      List.iter errors ~f:(fun err ->
        Console.print_user_message (Dune_rpc.Diagnostic.to_user_message err))
    | Json ->
      errors
      |> List.map ~f:Rpc.Rpc_common.json_of_diagnostic
      |> Json.list
      |> Json.to_string
      |> print_endline)
;;

let command = Cmd.v info term
