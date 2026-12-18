open Import

let info =
  let doc = "Fetch and return errors from the current build." in
  Cmd.info "diagnostics" ~doc
;;

let term =
  let+ (builder : Common.Builder.t) = Common.Builder.term in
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
    List.iter errors ~f:(fun (err : Dune_rpc.Diagnostic.t) ->
      Console.print_user_message (Dune_rpc.Diagnostic.to_user_message err);
      List.iter err.related ~f:(fun { Dune_rpc.Diagnostic.Related.loc; message } ->
        Console.print_user_message
          (User_message.make ~loc:(Loc.of_lexbuf_loc loc) [ message ]))))
;;

let command = Cmd.v info term
