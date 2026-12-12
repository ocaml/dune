open Import

let info =
  let doc =
    "List all RPC requests and notifications supported by the running server and their \
     versions."
  in
  Cmd.info "list" ~doc
;;

let format_section title entries =
  [ Pp.textf "%s:" title
  ; Pp.enumerate entries ~f:(fun (method_, versions) ->
      let versions = List.map versions ~f:Int.to_string |> String.concat ~sep:", " in
      Pp.textf "%s (%s)" (Dune_rpc.Method.Name.to_string method_) versions)
  ]
;;

let term =
  let+ (builder : Common.Builder.t) = Common.Builder.term
  and+ wait = Rpc_common.wait_term in
  Rpc_common.client_term builder
  @@ fun () ->
  let open Fiber.O in
  let+ { Dune_rpc_impl.Decl.List_methods.requests; notifications } =
    Rpc_common.fire_request
      ~name:"list_cmd"
      ~wait
      ~warn_forwarding:false
      builder
      Dune_rpc_impl.Decl.list_methods
      ()
  in
  Console.print (format_section "Requests" requests);
  Console.print (format_section "Notifications" notifications)
;;

let cmd = Cmd.v info term
