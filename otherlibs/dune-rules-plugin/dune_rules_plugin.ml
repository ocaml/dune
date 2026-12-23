module Rpc = Dune_rpc.Private
module Protocol = Rpc.Rule_plugin
module Loc = Protocol.Loc

module Sexp = struct
  include Protocol.Sexp

  let list xs = List xs
  let quoted s = Quoted_string s

  let var name =
    if String.equal name "" then invalid_arg "Sexp.var: empty variable name";
    Template
      { Template.quoted = false
      ; parts = [ Pform { Template.Pform.loc = Loc.none; name; payload = None } ]
      ; loc = Loc.none
      }
  ;;

  let macro name payload =
    if String.equal name "" then invalid_arg "Sexp.macro: empty macro name";
    if String.equal payload "" then invalid_arg "Sexp.macro: empty macro payload";
    Template
      { Template.quoted = false
      ; parts =
          [ Pform
              { Template.Pform.loc = Loc.none
              ; name
              ; payload = Some (Template.Pform.Payload.of_string payload)
              }
          ]
      ; loc = Loc.none
      }
  ;;

  let parse ~mode str =
    match Parser.parse_string ~fname:"<plugin>" ~mode str with
    | res -> res
    | exception exn ->
      (match Protocol.user_error_of_exn exn with
       | Some msg -> invalid_arg (Protocol.user_message_to_string msg)
       | None -> raise exn)
  ;;

  let parse_single str = parse ~mode:Single str |> Ast.remove_locs
  let parse_many str = parse ~mode:Many str |> List.map Ast.remove_locs
end

let error = Protocol.user_error

module Make
    (Fiber : Rpc.Fiber)
    (Chan : sig
       type t
     end)
    (Client : Rpc.Client.S with type 'a fiber := 'a Fiber.t and type chan := Chan.t) =
struct
  module Request = struct
    type t = Protocol.Request.t

    let loc { Protocol.Request.loc; _ } = loc
    let arguments { Protocol.Request.arguments; _ } = arguments
    let decode = Protocol.Request.decode
  end

  let run chan ~f =
    let id =
      match Sys.getenv_opt Protocol.instance_id_env_var with
      | Some encoded ->
        (match Csexp.parse_string encoded with
         | Ok id -> Rpc.Id.make id
         | Error (_, message) -> invalid_arg message)
      | None ->
        invalid_arg
          (Printf.sprintf
             "%s is not set; this program must be started by Dune"
             Protocol.instance_id_env_var)
    in
    let initialize = Rpc.Initialize.Request.create ~id in
    let handle_request req =
      let open Fiber.O in
      let+ result = Fiber.collect_errors (fun () -> f req) in
      match result with
      | Ok sexps -> Ok sexps
      | Error [ exn ] ->
        (match Protocol.user_error_of_exn exn with
         | Some msg -> Error msg
         | None -> raise exn)
      | Error (exn :: _) -> raise exn
      | Error [] ->
        invalid_arg "Dune_rules_plugin: Fiber.collect_errors returned no exceptions"
    in
    let private_menu = [ Client.Handle_request (Protocol.load_rules, handle_request) ] in
    Client.connect_with_menu ~private_menu chan initialize ~f:Client.disconnected
  ;;
end
