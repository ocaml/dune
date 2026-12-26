open Import
open Dune_rpc

module Status = struct
  module Menu = struct
    type t =
      | Uninitialized
      | Menu of (Method.Name.t * int) list

    let sexp =
      let open Conv in
      let menu = constr "menu" (list (pair Method.Name.sexp int)) (fun m -> Menu m) in
      let uninitialized = constr "stage1" unit (fun () -> Uninitialized) in
      let variants = [ econstr menu; econstr uninitialized ] in
      sum variants (function
        | Uninitialized -> case () uninitialized
        | Menu m -> case m menu)
    ;;
  end

  type t = { clients : (Id.t * Menu.t) list }

  let sexp =
    let open Conv in
    let to_ clients = { clients } in
    let from { clients } = clients in
    iso (list (pair Id.sexp Menu.sexp)) to_ from
  ;;

  let v1 = Decl.Request.make_current_gen ~req:Conv.unit ~resp:sexp ~version:1

  let decl =
    Decl.Request.make ~method_:(Method.Name.of_string "status") ~generations:[ v1 ]
  ;;
end

module Pkg_enabled = struct
  let v1 =
    Decl.Request.make_current_gen
      ~req:Conv.unit
      ~resp:(Conv.enum [ "enabled", true; "disabled", false ])
      ~version:1
  ;;

  let decl =
    Decl.Request.make ~method_:(Method.Name.of_string "pkg-enabled") ~generations:[ v1 ]
  ;;
end

module Queue_overflow = struct
  type response =
    | Ok
    | Not_in_watch_mode
    | Build_failed

  let v1 =
    Decl.Request.make_current_gen
      ~req:Conv.unit
      ~resp:
        (Conv.enum
           [ "ok", Ok
           ; "not-in-watch-mode", Not_in_watch_mode
           ; "build-failed", Build_failed
           ])
      ~version:1
  ;;

  let decl =
    Decl.Request.make
      ~method_:(Method.Name.of_string "simulate-file-watcher-queue-overflow")
      ~generations:[ v1 ]
  ;;
end

module List_methods = struct
  type t =
    { requests : (Method.Name.t * Method.Version.t list) list
    ; notifications : (Method.Name.t * Method.Version.t list) list
    }

  let sexp =
    let open Conv in
    let entries = list (pair Method.Name.sexp (list int)) in
    record
      (Record.make (fun requests notifications -> { requests; notifications })
       |> Record.field "requests" (required entries) ~get:(fun { requests; _ } ->
         requests)
       |> Record.field
            "notifications"
            (required entries)
            ~get:(fun { notifications; _ } -> notifications)
       |> Record.finish)
  ;;

  let v1 = Decl.Request.make_current_gen ~req:Conv.unit ~resp:sexp ~version:1

  let decl =
    Decl.Request.make ~method_:(Method.Name.of_string "list-methods") ~generations:[ v1 ]
  ;;
end

module Resolve_program = struct
  type request =
    { context : string
    ; dir : string
    ; prog : string
    }

  let request_sexp =
    let open Conv in
    record
      (Record.make (fun context dir prog -> { context; dir; prog })
       |> Record.field "context" (required string) ~get:(fun { context; _ } -> context)
       |> Record.field "dir" (required string) ~get:(fun { dir; _ } -> dir)
       |> Record.field "prog" (required string) ~get:(fun { prog; _ } -> prog)
       |> Record.finish)
  ;;

  type response =
    | Build of string
    | External of string
    | Not_found of string list
    | Not_in_watch_mode
    | Build_failed of Compound_user_error.t list

  let response_sexp =
    let open Conv in
    let build = constr "build" string (fun p -> Build p) in
    let external_ = constr "external" string (fun p -> External p) in
    let not_found = constr "not_found" (list string) (fun c -> Not_found c) in
    let not_in_watch_mode =
      constr "not_in_watch_mode" unit (fun () -> Not_in_watch_mode)
    in
    let build_failed =
      constr "build_failed" (list Compound_user_error.sexp) (fun errs ->
        Build_failed errs)
    in
    sum
      [ econstr build
      ; econstr external_
      ; econstr not_found
      ; econstr not_in_watch_mode
      ; econstr build_failed
      ]
      (function
        | Build p -> case p build
        | External p -> case p external_
        | Not_found c -> case c not_found
        | Not_in_watch_mode -> case () not_in_watch_mode
        | Build_failed errs -> case errs build_failed)
  ;;

  let v1 = Decl.Request.make_current_gen ~req:request_sexp ~resp:response_sexp ~version:1

  let decl =
    Decl.Request.make
      ~method_:(Method.Name.of_string "resolve-program")
      ~generations:[ v1 ]
  ;;
end

let status = Status.decl
let pkg_enabled = Pkg_enabled.decl
let simulate_file_watcher_queue_overflow = Queue_overflow.decl
let list_methods = List_methods.decl
let resolve_program = Resolve_program.decl
