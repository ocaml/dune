open Import

module Event = struct
  type t =
    | Live
    | Validated
end

(** Memo nodes can have some special features, for example, [cutoff]
    predicates. *)
module Node_kind : sig
  type ('i, 'o) t

  val create
    :  cutoff:('o -> 'o -> bool) option
    -> on_event:('i -> Event.t -> unit) option
    -> ('i, 'o) t

  (** Does the [new_value] differ from the [old_value]? *)
  val output_changed : ('i, 'o) t -> old_value:'o -> new_value:'o -> bool

  (** If this function returns [false], [output_changed] is guaranteed to return
      [true] for any pair of values. *)
  val has_cutoff : _ t -> bool

  (** Notify the node about an event. *)
  val notify : ('i, _) t -> 'i -> Event.t -> unit
end = struct
  (* This is a product of two options, flattened to avoid unnecessary
     indirections. Note that only a small number of [t]s have event tracking. *)
  type ('i, 'o) t =
    | Vanilla
    | With_event_tracker of { on_event : 'i -> Event.t -> unit }
    | With_cutoff of { equal : 'o -> 'o -> bool }
    | With_cutoff_and_event_tracker of
        { equal : 'o -> 'o -> bool
        ; on_event : 'i -> Event.t -> unit
        }

  let create ~cutoff ~on_event =
    match cutoff, on_event with
    | None, None -> Vanilla
    | None, Some on_event -> With_event_tracker { on_event }
    | Some equal, None -> With_cutoff { equal }
    | Some equal, Some on_event -> With_cutoff_and_event_tracker { equal; on_event }
  ;;

  let output_changed t ~old_value ~new_value =
    match t with
    | Vanilla | With_event_tracker _ -> true
    | With_cutoff { equal } | With_cutoff_and_event_tracker { equal; on_event = _ } ->
      not (equal old_value new_value)
  ;;

  let has_cutoff = function
    | Vanilla | With_event_tracker _ -> false
    | With_cutoff _ | With_cutoff_and_event_tracker _ -> true
  ;;

  let notify t input event =
    match t with
    | Vanilla | With_cutoff _ -> ()
    | With_event_tracker { on_event }
    | With_cutoff_and_event_tracker { on_event; equal = _ } -> on_event input event
  ;;
end

module type To_dyn = sig
  type t

  val to_dyn : t -> Dyn.t
end

type ('i, 'o) t =
  { name : string
  ; (* [witness] is [Some] only for named tables, which may be downcast to their
         input type via [as_instance_of]; it is [None] for lazy values, stack
         frames, and variables, avoiding a [Type_eq.Id.t] allocation per such cell.
         If [witness] precedes the functional values ([input_to_dyn], [f], and the
         closures inside [node_kind]), polymorphic comparison works for [Spec.t]s. *)
    witness : 'i Type_eq.Id.t option
  ; input_to_dyn : 'i -> Dyn.t
  ; node_kind : ('i, 'o) Node_kind.t
  ; f : 'i -> 'o Fiber.t
  ; human_readable_description : ('i -> User_message.Style.t Pp.t option) option
  }

let create
      (type a)
      ~name
      ~input:(module Input : To_dyn with type t = a)
      ~human_readable_description
      ~cutoff
      ?(witness = false)
      ?on_event
      f
  =
  { name
  ; input_to_dyn = Input.to_dyn
  ; node_kind = Node_kind.create ~cutoff ~on_event
  ; witness = (if witness then Some (Type_eq.Id.create ()) else None)
  ; f
  ; human_readable_description
  }
;;

let output_changed t ~old_value ~new_value =
  Node_kind.output_changed t.node_kind ~old_value ~new_value
;;

let has_cutoff t = Node_kind.has_cutoff t.node_kind
let notify t input event = Node_kind.notify t.node_kind input event
