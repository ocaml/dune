open Import
module Client = Root.Rpc.Client

let ( let** ) x f =
  let open Fiber.O in
  let* x = x in
  match x with
  | Ok s -> f s
  | Error e -> Fiber.return (Error e)
;;

let ( let++ ) x f =
  let open Fiber.O in
  let+ x = x in
  match x with
  | Ok s -> Ok (f s)
  | Error e -> Error e
;;

let rpc_error_of_exn = function
  | User_error.E msg -> Some msg
  | Dune_rpc.Response.Error.E e ->
    Some (User_error.make [ Pp.text (Dune_rpc.Response.Error.message e) ])
  | Dune_rpc.Version_error.E e ->
    Some (User_error.make [ Pp.text (Dune_rpc.Version_error.message e) ])
  | Dune_rpc.Client.Abort (Server_aborted { Dune_rpc.Message.message; payload = _ }) ->
    Some (User_error.make [ Pp.text message ])
  | Dune_rpc.Client.Abort (Invalid_session _) as exn ->
    Some (User_error.make [ Pp.text (Printexc.to_string exn) ])
  | Dune_util.Report_error.Already_reported ->
    Some (User_error.make [ Pp.text "Connection terminated." ])
  | Unix.Unix_error (error, syscall, arg) ->
    Some
      (User_error.make
         [ Unix_error.Detailed.pp (Unix_error.Detailed.create error ~syscall ~arg) ])
  | _ -> None
;;

(** Get the status of a server at a given location *)
let server_status ~where =
  (* TODO: add timeout for status check *)
  let open Fiber.O in
  let** conn = Client.Connection.connect where in
  Fiber.collect_errors (fun () ->
    Dune_rpc_impl.Client.client
      conn
      (Dune_rpc.Initialize.Request.create ~id:(Dune_rpc.Id.make (Sexp.Atom "status")))
      ~f:(fun session ->
        let** decl =
          Client.Versioned.prepare_request
            session
            (Dune_rpc.Decl.Request.witness Dune_rpc_impl.Decl.status)
          >>| Result.map_error ~f:(fun e ->
            User_error.make [ Pp.text (Dune_rpc.Version_error.message e) ])
        in
        let++ response =
          Client.request session decl ()
          >>| Result.map_error ~f:(fun e ->
            User_error.make [ Pp.text (Dune_rpc.Response.Error.message e) ])
        in
        response.Dune_rpc_impl.Decl.Status.clients))
  >>= function
  | Ok res -> Fiber.return res
  | Error exns ->
    (match
       List.partition_map exns ~f:(fun ({ Exn_with_backtrace.exn; _ } as exn_bt) ->
         match rpc_error_of_exn exn with
         | Some msg -> Left msg
         | None -> Right exn_bt)
     with
     | msg :: _, [] -> Fiber.return (Error msg)
     | _, (_ :: _ as unexpected) -> Fiber.reraise_all unexpected
     | [], [] -> Code_error.raise "Fiber.collect_errors returned empty error list" [])
;;

(** Get a list of registered Dunes from the RPC registry *)
let registered_dunes () : Dune_rpc.Registry.Dune.t list Fiber.t =
  let config = Dune_rpc.Registry.Config.create (Lazy.force Dune_util.xdg) in
  let registry = Dune_rpc.Registry.create config in
  let open Fiber.O in
  let+ (_result : (Dune_rpc.Registry.Refresh.t, exn) result) =
    Root.Rpc.Poll_active.poll registry
  in
  Dune_rpc.Registry.current registry
;;

(** The type of server statuses *)
type status =
  { root : string
  ; pid : Pid.t
  ; result : (int, string) result
  }

(** Fetch the status of a single Dune instance *)
let get_status (dune : Dune_rpc.Registry.Dune.t) =
  let root = Dune_rpc.Registry.Dune.root dune in
  let pid = Dune_rpc.Registry.Dune.pid dune |> Pid.of_int_exn in
  let where = Dune_rpc.Registry.Dune.where dune in
  let open Fiber.O in
  let+ result =
    server_status ~where
    >>| Result.map ~f:List.length
    >>| Result.map_error ~f:User_message.to_string
  in
  { root; pid; result }
;;

(** Print a list of statuses to the console *)
let print_statuses statuses =
  List.sort statuses ~compare:(fun x y -> String.compare x.root y.root)
  |> Pp.concat_map ~sep:Pp.space ~f:(fun { root; pid; result } ->
    Pp.concat
      ~sep:Pp.space
      [ Pp.textf "root: %s" root
      ; Pp.enumerate
          ~f:Fun.id
          [ Pp.textf "pid: %d" (Pid.to_int pid)
          ; Pp.textf
              "clients: %s"
              (match result with
               | Ok n -> string_of_int n
               | Error e -> e)
          ]
      ])
  |> Pp.vbox
  |> List.singleton
  |> Console.print
;;

let json_of_statuses statuses =
  List.sort statuses ~compare:(fun x y -> String.compare x.root y.root)
  |> List.map ~f:(fun { root; pid; result } ->
    let result_field =
      match result with
      | Ok n -> "clients", Json.int n
      | Error e -> "error", Json.string e
    in
    Json.assoc
      [ "root", Json.string root; "pid", Json.int (Pid.to_int pid); result_field ])
  |> Json.list
;;

let json_of_client (client, menu) =
  let id = Dune_rpc.Id.to_sexp client |> Sexp.to_string in
  let menu =
    match (menu : Dune_rpc_impl.Decl.Status.Menu.t) with
    | Uninitialized -> `Null
    | Menu menu ->
      List.map menu ~f:(fun (method_, version) ->
        Dune_rpc.Method.Name.to_string method_, Json.int version)
      |> Json.assoc
  in
  Json.assoc [ "id", Json.string id; "menu", menu ]
;;

let term =
  let+ builder = Common.Builder.term
  and+ format = Rpc_common.Output_format.term
  and+ all =
    Arg.(
      value
      & flag
      & info
          [ "all" ]
          ~doc:
            (Some
               "Show all running Dune instances together with their root, pids and \
                number of clients."))
  in
  Rpc_common.client_term builder
  @@ fun () ->
  let open Fiber.O in
  if all
  then
    let* dunes = registered_dunes () in
    let+ statuses = Fiber.parallel_map ~f:get_status dunes in
    match format with
    | Text -> print_statuses statuses
    | Json -> print_endline (Json.to_string (json_of_statuses statuses))
  else (
    let where = Rpc_common.active_server_exn () in
    let+ clients = server_status ~where >>| User_error.ok_exn in
    match format with
    | Text ->
      Console.print
        [ Pp.textf "Server is listening on %s" (Dune_rpc.Where.to_string where)
        ; Pp.text "Connected clients (including this one):"
        ];
      List.iter clients ~f:(fun (client, menu) ->
        let id = Dune_rpc.Id.to_sexp client |> Sexp.to_string in
        let message =
          match (menu : Dune_rpc_impl.Decl.Status.Menu.t) with
          | Uninitialized -> [ Pp.textf "Client [%s], conducting version negotiation" id ]
          | Menu menu ->
            [ Pp.textf "Client [%s] with the following RPC versions:" id
            ; Pp.enumerate menu ~f:(fun (method_, version) ->
                Pp.textf "%s: %d" (Dune_rpc.Method.Name.to_string method_) version)
            ]
        in
        Console.print message)
    | Json ->
      Json.assoc
        [ "where", Json.string (Dune_rpc.Where.to_string where)
        ; "clients", Json.list (List.map clients ~f:json_of_client)
        ]
      |> Json.to_string
      |> print_endline)
;;

let info =
  let doc = "show active connections" in
  Cmd.info "status" ~doc
;;

let cmd = Cmd.v info term
