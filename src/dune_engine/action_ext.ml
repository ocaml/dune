open Import
open Action.Ext

module Make (S : Spec_base) = struct
  module Spec = struct
    include S

    let id : (Path.t, Path.Build.t) t Type_eq.Id.t = Type_eq.Id.create ()
    let is_dynamic = false

    let encode t f g =
      let open Sexp in
      List [ Atom name; Atom (Int.to_string version); S.encode t f g ]
    ;;

    let action a ~ectx ~eenv =
      let open Fiber.O in
      let start = Time.now () in
      Dune_trace.emit ~buffered:true Action (fun () ->
        Dune_trace.Event.Action.start ~name ~start);
      let+ () = action a ~ectx ~eenv in
      Dune_trace.emit ~buffered:true Action (fun () ->
        Dune_trace.Event.Action.finish ~name ~start)
    ;;
  end

  let action p =
    let module M = struct
      type path = Path.t
      type target = Path.Build.t

      module Spec = Spec

      let v = p
    end
    in
    Action.Extension (module M)
  ;;

  let of_action = function
    | Action.Extension (module M) ->
      (match Type_eq.Id.same M.Spec.id Spec.id with
       | None -> None
       | Some eq -> Some (Type_eq.cast eq M.v))
    | _ -> None
  ;;
end
