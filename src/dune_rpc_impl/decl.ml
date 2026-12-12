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

let status = Status.decl
let pkg_enabled = Pkg_enabled.decl
let simulate_file_watcher_queue_overflow = Queue_overflow.decl
let list_methods = List_methods.decl
