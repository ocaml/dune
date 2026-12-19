open Stdune
open Fiber.O

module type Implicit_output = sig
  type t

  val name : string
  val union : t -> t -> t
end

type 'o t =
  { id : 'o Type_eq.Id.t
  ; name : string
  ; union : 'o -> 'o -> 'o
  }

type handler =
  | Handler :
      { type_ : 'o t
      ; so_far : 'o option ref
      }
      -> handler

let current_handler : handler option Fiber.Var.t = Fiber.Var.create None

let produce' ~union opt v =
  match !opt with
  | None -> opt := Some v
  | Some v0 -> opt := Some (union v0 v)
;;

let produce (type o) (type_ : o t) (value : o) =
  let+ current_handler = Fiber.Var.get current_handler in
  match current_handler with
  | None ->
    Code_error.raise
      "Implicit_output.produce called without any handler in dynamic scope"
      [ "type", String type_.name ]
  | Some (Handler h) ->
    (match Type_eq.Id.same type_.id h.type_.id with
     | Some Type_eq.T -> produce' ~union:type_.union h.so_far value
     | None ->
       Code_error.raise
         "Implicit_output.produce called with a handler for a different output"
         [ "type_handled", String h.type_.name; "type_produced", String type_.name ])
;;

let produce_opt t v =
  match v with
  | None -> Fiber.return ()
  | Some v -> produce t v
;;

let collect type_ f =
  (* If we don't delay the computation here, [output] becomes shared between
     future runs of the resulting fiber, causing the collected output to be
     duplicated. *)
  Fiber.of_thunk (fun () ->
    let output = ref None in
    Fiber.map
      (Fiber.Var.set current_handler (Some (Handler { type_; so_far = output })) f)
      ~f:(fun res -> res, !output))
;;

let forbid f = Fiber.Var.set current_handler None f

let add (type a) (module T : Implicit_output with type t = a) =
  { id = Type_eq.Id.create (); name = T.name; union = T.union }
;;
