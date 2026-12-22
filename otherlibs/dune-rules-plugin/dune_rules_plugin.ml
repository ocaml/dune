module Rpc = Dune_rpc.Private
module Protocol = Rpc.Rule_plugin
module Loc = Protocol.Loc
module Path = Protocol.Path

module Sexp = struct
  include Protocol.Sexp

  module Decoder = struct
    include Protocol.Sexp.Decoder

    let command cases =
      let* parser = enum cases in
      parser
    ;;

    let repeat1_list p =
      let+ first = p
      and+ rest = repeat p in
      first :: rest
    ;;

    let filename =
      let+ loc, s = located string in
      match Path.Filename.of_string s with
      | Some fn -> fn
      | None -> Protocol.user_error ~loc (Printf.sprintf "Invalid filename %S" s)
    ;;
  end

  let list xs = List xs
  let quoted s = Quoted_string s
  let string = atom_or_quoted_string
  let form name args = List (atom name :: args)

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

module Query = struct
  type 'a t =
    | Return : 'a -> 'a t
    | Map : 'a t * ('a -> 'b) -> 'b t
    | Both : 'a t * 'b t -> ('a * 'b) t
    | All : 'a t list -> 'a list t
    | Leaf : Protocol.Query.t * (Protocol.Query.Response.t -> 'a) -> 'a t

  let return x = Return x
  let map t ~f = Map (t, f)
  let both a b = Both (a, b)
  let all ts = All ts

  module O = struct
    let ( let+ ) t f = map t ~f
    let ( and+ ) = both
  end

  let profile =
    Leaf
      ( Protocol.Query.Profile
      , function
        | Protocol.Query.Response.Profile profile -> profile
        | _ -> invalid_arg "Dune_rules_plugin.Query: unexpected response for profile" )
  ;;

  let ocaml_config name =
    Leaf
      ( Protocol.Query.Ocaml_config name
      , function
        | Protocol.Query.Response.Ocaml_config value -> value
        | _ -> invalid_arg "Dune_rules_plugin.Query: unexpected response for ocaml_config"
      )
  ;;

  module Dir_contents = Protocol.Query.Dir_contents

  let file_exists path =
    Leaf
      ( Protocol.Query.File_exists path
      , function
        | Protocol.Query.Response.File_exists exists -> exists
        | _ -> invalid_arg "Dune_rules_plugin.Query: unexpected response for file_exists"
      )
  ;;

  let dir_exists path =
    Leaf
      ( Protocol.Query.Dir_exists path
      , function
        | Protocol.Query.Response.Dir_exists exists -> exists
        | _ -> invalid_arg "Dune_rules_plugin.Query: unexpected response for dir_exists"
      )
  ;;

  let file_contents path =
    Leaf
      ( Protocol.Query.File_contents path
      , function
        | Protocol.Query.Response.File_contents contents -> contents
        | _ ->
          invalid_arg "Dune_rules_plugin.Query: unexpected response for file_contents" )
  ;;

  let read_dir path =
    Leaf
      ( Protocol.Query.Read_dir path
      , function
        | Protocol.Query.Response.Read_dir contents -> contents
        | _ -> invalid_arg "Dune_rules_plugin.Query: unexpected response for read_dir" )
  ;;

  let collect (type a) (t : a t) : Protocol.Query.t list =
    let seen = Hashtbl.create 8 in
    let rec loop : type a. Protocol.Query.t list -> a t -> Protocol.Query.t list =
      fun acc -> function
        | Return _ -> acc
        | Map (t, _) -> loop acc t
        | Both (a, b) -> loop (loop acc a) b
        | All ts -> List.fold_left loop acc ts
        | Leaf (q, _) ->
          if Hashtbl.mem seen q
          then acc
          else (
            Hashtbl.add seen q ();
            q :: acc)
    in
    List.rev (loop [] t)
  ;;

  let rec decode : type a. a t -> (Protocol.Query.t -> Protocol.Query.Response.t) -> a =
    fun t lookup ->
    match t with
    | Return x -> x
    | Map (t, f) -> f (decode t lookup)
    | Both (a, b) -> decode a lookup, decode b lookup
    | All ts -> List.map (fun t -> decode t lookup) ts
    | Leaf (q, parse) -> parse (lookup q)
  ;;
end

let error = Protocol.user_error
let errorf ~loc fmt = Printf.ksprintf (error ~loc) fmt
let where_from_env = Protocol.where_from_env

module Make
    (Fiber : Rpc.Fiber)
    (Chan : sig
       type t
     end)
    (Client : Rpc.Client.S with type 'a fiber := 'a Fiber.t and type chan := Chan.t) =
struct
  module Request = struct
    type t =
      { id : Protocol.Invocation_id.t
      ; dir : Path.t
      ; project_root : Path.t
      ; loc : Loc.t
      ; arguments : Sexp.Ast.t list
      ; client : Client.t
      ; query_request :
          ( Protocol.Query.Request.t
            , Protocol.Query.Response.t list )
            Client.Versioned.request
            option
      }

    let loc { loc; _ } = loc
    let dir { dir; _ } = dir
    let project_root { project_root; _ } = project_root
    let arguments { arguments; _ } = arguments

    let decode decoder { loc; arguments; _ } =
      Protocol.Request.decode decoder ~loc arguments
    ;;

    let error { loc; _ } msg = error ~loc msg
    let errorf { loc; _ } fmt = errorf ~loc fmt

    let query { id; client; query_request; _ } q =
      match Query.collect q with
      | [] ->
        Fiber.return
          (Query.decode q (fun _ -> invalid_arg "Dune_rules_plugin.Query: internal error"))
      | queries ->
        let query_request =
          match query_request with
          | Some req -> req
          | None ->
            invalid_arg
              "Dune_rules_plugin.Request.query: unsupported by this version of Dune"
        in
        let open Fiber.O in
        let+ result =
          Client.request client query_request { Protocol.Query.Request.id; queries }
        in
        (match result with
         | Ok responses ->
           if List.length responses <> List.length queries
           then invalid_arg "Dune_rules_plugin.Request.query: mismatched response count";
           let table = Hashtbl.create (List.length queries) in
           List.iter2 (Hashtbl.add table) queries responses;
           Query.decode q (Hashtbl.find table)
         | Error err ->
           invalid_arg
             ("Dune_rules_plugin.Request.query: " ^ Rpc.Response.Error.message err))
    ;;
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
    let ready = Fiber.Ivar.create () in
    let handle_request { Protocol.Request.id; dir; project_root; loc; arguments } =
      let open Fiber.O in
      let* client, query_request = Fiber.Ivar.read ready in
      let req =
        { Request.id; dir; project_root; loc; arguments; client; query_request }
      in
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
    let private_menu =
      [ Client.Handle_request
          (Rpc.Decl.Both.Request.callee Protocol.load_rules, handle_request)
      ; Client.Request (Rpc.Decl.Both.Request.caller Protocol.query)
      ]
    in
    Client.connect_with_menu ~private_menu chan initialize ~f:(fun client ->
      let open Fiber.O in
      let* query_request =
        let+ prepared =
          Client.Versioned.prepare_request
            client
            (Rpc.Decl.Both.Request.caller Protocol.query)
        in
        match prepared with
        | Ok req -> Some req
        | Error _ -> None
      in
      let* () = Fiber.Ivar.fill ready (client, query_request) in
      Client.disconnected client)
  ;;
end
