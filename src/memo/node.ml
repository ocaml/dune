module Metrics0 = Metrics
open! Import
module Metrics = Metrics0
module Event = Spec.Event
include Fiber
open Fiber.O
module Id = Id.Make ()

module M = struct
  module Import = struct
    module Dag = Dag
  end

  (* A node's lifecycle state. The node's [value], [runs] and [deps] are stored
     flat on the node (see [Dep_node.t]) rather than inside the state, so a node
     keeps its value across state transitions (e.g. an invalidated node keeps its
     old value for the early cutoff check).

     [Not_cached] is the state of a freshly created (never computed) node or a
     node that has been invalidated; [Out_of_date] marks a node found stale
     while restoring it. Both lead to a recomputation, but only [Not_cached]
     fires a [Live] event on recompute (an [Out_of_date] node already fired
     [Live] when it started restoring). *)
  module rec State : sig
    type t =
      | Cached
      | Not_cached
      | Out_of_date
      | Restoring of
          { restore_from_cache : Cycle_error.t Changed_or_not.t Computation0.t }
      | Computing of { compute : unit Computation0.t }
  end =
    State

  and Custom_stack_frame : sig
    type t =
      { id : Id.t
        (* [id] is placed first so polymorphic comparison in [Exn_set] never
           reaches [human_readable_description]. *)
      ; human_readable_description : unit -> User_message.Style.t Pp.t
      }
  end =
    Custom_stack_frame

  and Stack_frame : sig
    type t =
      | Dep_node : (_, _) Dep_node.t -> t
      | Custom of Custom_stack_frame.t
  end =
    Stack_frame

  and Dep_node : sig
    type ('i, 'o) t =
      { id : Id.t
        (* If [id] is placed first in this data structure, then polymorphic
             comparison for dep nodes works fine regardless of the other fields.
             At the moment polymorphic comparison is used for [Exn_set], but we
             hope to change that. *)
      ; spec : ('i, 'o) Spec.t
      ; input : 'i
      ; mutable state : State.t
      ; mutable value : 'o Value0.t
      ; (* We store [last_changed_at] and [last_validated_at] for early cutoff,
             packed into a single immediate [Run.Pair.t] to save memory. See
             Section 5.2.2 of "Build Systems a la Carte: Theory and Practice" for
             more details (https://doi.org/10.1017/S0956796820000088).

             - [last_changed_at] is the run when the value changed last time.

             - [last_validated_at] is the run when the value was last confirmed as
               up to date. Invariant: [last_changed_at <= last_validated_at].

             Consider a dependency [dep] of a node [caller]. If [dep]'s
             [last_changed_at] is greater than [caller]'s [last_validated_at],
             then the [dep]'s value has changed since it had been previously used
             by the [caller] and therefore the [caller] needs to be recomputed. *)
        mutable runs : Run.Pair.t
      ; (* The list of dependencies [deps], as captured at [last_validated_at].
             [deps] should be listed in the order in which they were depended on,
             to avoid recomputing dependencies that are no longer relevant and to
             eliminate spurious dependency cycles. Asynchronous functions induce a
             partial (rather than total) order on dependencies, so [deps] should be
             a linearisation of this partial order. *)
        mutable deps : (packed, Custom_stack_frame.t) Deps.t
      }

    and packed = T : (_, _) t -> packed [@@unboxed]
  end =
    Dep_node

  and Cycle_error : sig
    type t = Stack_frame.t list

    exception E of t
  end = struct
    type t = Stack_frame.t list

    exception E of t
  end

  and Error : sig
    type t =
      { exn : exn
      ; rev_stack : Stack_frame.t list
      }

    exception E of t
  end = struct
    type t =
      { exn : exn
      ; rev_stack : Stack_frame.t list
      }

    exception E of t
  end

  and Exn_set : (Set.S with type elt = Exn_with_backtrace.t) = struct
    module C = Comparable.Make (struct
        type t = Exn_with_backtrace.t

        let unwrap = function
          | Error.E { exn; _ } -> exn
          | exn -> exn
        ;;

        let compare { Exn_with_backtrace.exn; backtrace = _ } (t : t) =
          Poly.compare (unwrap exn) (unwrap t.exn)
        ;;

        let to_dyn = Exn_with_backtrace.to_dyn
      end)

    include C.Set
  end

  and Collect_errors0 : sig
    type t =
      { exns : Exn_set.t
      ; reproducible : bool
      }
  end =
    Collect_errors0

  and Value0 : sig
    type 'a t =
      | Ok of 'a
      | Error of Collect_errors0.t
      | Uninitialized
  end =
    Value0

  and Dag_node_value : sig
    type t =
      { dep_node : Dep_node.packed
      ; (* Maps each child [Dag.node] ID added from this caller to the custom
           stack frames between this caller and that child on the call stack
           (in caller-to-callee order). Serves dual purpose:
           (1) prevents adding the same edge twice to the cycle-detection DAG;
           (2) marks callers already added to the DAG and lets us reconstruct
               custom stack frames in cycle error reports without adding them
               as vertices in the DAG. *)
        mutable children_added_to_dag : Custom_stack_frame.t list Dag.Id.Map.t
      }
  end =
    Dag_node_value

  and Dag : (Import.Dag.S with type value := Dag_node_value.t) =
    Import.Dag.Make
      (struct
        type t = Dag_node_value.t
      end)
      ()

  (* This is similar to [type t = Dag.node Lazy.t] but avoids creating a closure
     with a [dep_node]; the latter is available when we need to [force] a [t]. *)
  and Lazy_dag_node : sig
    type t = Dag.node Option.Unboxed.t ref
  end =
    Lazy_dag_node

  (* A "computation" is represented by an [ivar], filled when the computation is
     finished, and a [dag_node], used for cycle detection before getting blocked
     on reading the [ivar]. When a run completes, all computations are garbage
     collected because we no longer hold any references to them. *)
  and Computation0 : sig
    type 'a t =
      { ivar : 'a Fiber.Ivar.t
      ; dag_node : Lazy_dag_node.t
      }
  end =
    Computation0
end

module Custom_stack_frame = struct
  include M.Custom_stack_frame

  let create ~human_readable_description = { id = Id.gen (); human_readable_description }
end

module Dep_node = struct
  include M.Dep_node

  let input_to_dyn (type i) (node : (i, _) t) =
    let (module Input : Store_intf.Input with type t = i) = node.spec.input in
    Input.to_dyn node.input
  ;;

  let to_dyn_without_state t = Dyn.Tuple [ String t.spec.name; input_to_dyn t ]
  let last_changed_at t = Run.Pair.last_changed_at t.runs
  let last_validated_at t = Run.Pair.last_validated_at t.runs

  module Packed = struct
    type t = packed

    let id (T t) = t.id
    let equal (T a) (T b) = Id.equal a.id b.id
    let to_dyn_without_state (T t) = to_dyn_without_state t
  end
end

module Stack_frame = struct
  include M.Stack_frame

  let of_dep_node_packed (Dep_node.T t) = Dep_node t

  let id = function
    | Dep_node t -> t.id
    | Custom { id; _ } -> id
  ;;

  let equal a b = Id.equal (id a) (id b)

  let name = function
    | Dep_node t -> t.spec.name
    | Custom _ -> "stack-frame"
  ;;

  let input = function
    | Dep_node t -> Dep_node.input_to_dyn t
    | Custom _ -> Dyn.Unit
  ;;

  let to_dyn = function
    | Dep_node t -> Dep_node.to_dyn_without_state t
    | Custom _ -> Dyn.Tuple [ String "stack-frame"; Unit ]
  ;;

  let as_instance_of (type i) t (witness : i Type_eq.Id.t) : i option =
    match t with
    | Custom _ -> None
    | Dep_node t ->
      (match t.spec.witness with
       | None -> None
       | Some w ->
         (match Type_eq.Id.same witness w with
          | Some Type_eq.T -> Some t.input
          | None -> None))
  ;;

  let human_readable_description = function
    | Dep_node t -> Option.bind t.spec.human_readable_description ~f:(fun f -> f t.input)
    | Custom { human_readable_description; _ } -> Some (human_readable_description ())
  ;;
end

module Cycle_error = struct
  include M.Cycle_error

  let get t = t
  let to_dyn = Dyn.list Stack_frame.to_dyn
end

module Error = struct
  include M.Error

  let rotate_cycle ~is_desired_head cycle =
    match List.split_while cycle ~f:(fun elem -> not (is_desired_head elem)) with
    | _, [] -> None
    | prefix, suffix -> Some (suffix @ prefix)
  ;;

  let shorten_stack_leading_to_cycle ~rev_stack cycle =
    let ids_in_cycle = Id.Set.of_list_map cycle ~f:Stack_frame.id in
    match
      List.split_while
        ~f:(fun frame -> not (Id.Set.mem ids_in_cycle (Stack_frame.id frame)))
        rev_stack
    with
    | rev_stack, [] -> rev_stack, cycle
    | rev_stack, node_in_cycle :: _ ->
      let cycle =
        rotate_cycle ~is_desired_head:(Stack_frame.equal node_in_cycle) (List.rev cycle)
        |> Option.value_exn
        |> List.rev
      in
      rev_stack, cycle
  ;;

  let get_exn_and_stack t =
    match t.exn with
    | Cycle_error.E cycle ->
      let rev_stack, cycle =
        shorten_stack_leading_to_cycle ~rev_stack:t.rev_stack cycle
      in
      Cycle_error.E cycle, List.rev rev_stack
    | exn -> exn, List.rev t.rev_stack
  ;;

  let get t = fst (get_exn_and_stack t)
  let stack t = snd (get_exn_and_stack t)

  let extend_stack exn ~stack_frame =
    E
      (match exn with
       | E t -> { t with rev_stack = stack_frame :: t.rev_stack }
       | _ -> { exn; rev_stack = [ stack_frame ] })
  ;;

  let to_dyn t =
    let open Dyn in
    record [ "exn", Exn.to_dyn t.exn; "stack", Dyn.list Stack_frame.to_dyn (stack t) ]
  ;;
end

module Exn_set = M.Exn_set

module Collect_errors_monoid = struct
  module T = struct
    type t = M.Collect_errors0.t =
      { exns : Exn_set.t
      ; reproducible : bool
      }

    let empty = { exns = Exn_set.empty; reproducible = true }

    let combine
          { exns = exns1; reproducible = reproducible1 }
          { exns = exns2; reproducible = reproducible2 }
      =
      { exns = Exn_set.union exns1 exns2; reproducible = reproducible1 && reproducible2 }
    ;;
  end

  include T
  include Monoid.Make (T)
end

module Value = struct
  type 'a t = 'a M.Value0.t =
    | Ok of 'a
    | Error of Collect_errors_monoid.t
    | Uninitialized

  let get_exn_error t ~map_exn =
    match t with
    | Ok _ -> Code_error.raise "Value.get_exn_error called on a value" []
    | Error { Collect_errors_monoid.exns; reproducible = _ } ->
      Fiber.reraise_all
        (Exn_set.to_list_map exns ~f:(fun (exn : Exn_with_backtrace.t) ->
           { exn with exn = map_exn exn.exn }))
    | Uninitialized ->
      Code_error.raise "Value.get_exn_error called on an uninitialized value" []
  ;;
end

module Dag = M.Dag

(* This is similar to [type t = Dag.node Lazy.t] but avoids creating a closure
   with a [dep_node]; the latter is available when we need to [force] a [t]. *)
module Lazy_dag_node = struct
  include M.Lazy_dag_node

  let create () = ref Option.Unboxed.none

  let force t ~(dep_node : Dep_node.Packed.t) =
    Option.Unboxed.match_
      !t
      ~some:(fun (dag_node : Dag.node) -> dag_node)
      ~none:(fun () ->
        let (dag_node : Dag.node) =
          Counter.incr Metrics.Cycle_detection.nodes;
          Dag.create_node
            { M.Dag_node_value.dep_node; children_added_to_dag = Dag.Id.Map.empty }
        in
        t := Option.Unboxed.some dag_node;
        dag_node)
  ;;
end

module Computation0 = struct
  include M.Computation0

  let create () = { ivar = Fiber.Ivar.create (); dag_node = Lazy_dag_node.create () }
end

(* Has the node's [new_value] changed relative to its [old_value], according to
   the cutoff predicate? A fresh ([Uninitialized]) value always counts as
   changed, as does any transition into or out of a non-reproducible error. *)
let value_changed (node : _ Dep_node.t) old_value new_value =
  match (old_value : _ Value.t), (new_value : _ Value.t) with
  | Uninitialized, _ | _, Uninitialized -> true
  | Error { reproducible = false; _ }, _
  | _, Error { reproducible = false; _ }
  | Error _, Ok _
  | Ok _, Error _ -> true
  | Ok old_value, Ok new_value -> Spec.output_changed node.spec ~old_value ~new_value
  | ( Error { exns = prev_exns; reproducible = true }
    , Error { exns = cur_exns; reproducible = true } ) ->
    not (Exn_set.equal prev_exns cur_exns)
;;

(* Mark a node as up to date in the current run: its state becomes [Cached] and
   [last_validated_at] is bumped to the current run. *)
let validate_value (node : _ Dep_node.t) =
  node.runs
  <- Run.Pair.with_last_validated_at node.runs ~last_validated_at:(Run.current ());
  node.state <- Cached;
  Spec.notify node.spec node.input Validated
;;

(* Store a freshly computed (or restored) [value] and [deps] on the node and mark
   it validated. If [value] is unchanged according to the cutoff, we keep the old
   [last_changed_at] (early cutoff) but still refresh [deps] and the
   [last_validated_at] timestamp. *)
let update_value (node : _ Dep_node.t) value ~deps =
  if value_changed node node.value value
  then (
    node.value <- value;
    let now = Run.current () in
    (* Bump both timestamps in a single write so the
       [last_changed_at <= last_validated_at] invariant of [Run.Pair.t] is never
       violated. [validate_value] below rewrites [runs] again, but with the same
       [last_validated_at = now], so the result is unchanged. *)
    node.runs <- Run.Pair.create ~last_changed_at:now ~last_validated_at:now);
  node.deps <- deps;
  validate_value node
;;

(* The dependencies of a node, if it is up to date in the current run. *)
let get_cached_deps_in_current_run (node : _ Dep_node.t) =
  match node.state with
  | Cached ->
    if Run.is_current (Dep_node.last_validated_at node) then Some node.deps else None
  | Not_cached | Out_of_date | Restoring _ | Computing _ -> None
;;

module State = struct
  include M.State

  let to_dyn = function
    | Cached -> Dyn.variant "Cached" []
    | Not_cached -> Dyn.variant "Not_cached" []
    | Out_of_date -> Dyn.variant "Out_of_date" []
    | Restoring _ -> Dyn.variant "Restoring" [ Opaque ]
    | Computing _ -> Dyn.variant "Computing" [ Opaque ]
  ;;
end

(* There are two approaches to invalidating memoization nodes. Currently, when a
   node is invalidated by calling [invalidate], only the node itself is
   marked as "changed" (by setting its [state] to [Out_of_date]). Then the whole
   graph is marked as "possibly changed" by calling [Run.restart ()] that makes
   all remaining [last_validated_at : Run.t] values out of date in O(1) time. In
   the next run, the whole graph is traversed from top to bottom to discover
   "actual changes" and recompute all the nodes affected by these changes. One
   disadvantage of this approach is that the whole graph needs to be traversed
   even if only a small part of it depends on the set of invalidated nodes.

   An alternative approach is as follows. When [invalidate] is called,
   recursively mark all of its reverse dependencies as "possibly changed". Then,
   in the next run, traverse only the marked part of graph (instead of the whole
   graph as we do currently). One disadvantage of this approach is that every
   node needs to store a list of its reverse dependencies, which introduces
   cyclic memory references and complicates garbage collection. Another issue is
   that recursively marking all reverse dependencies as "possibly changed" can
   still result in marking too much, because there is no way to take the cutoff
   predicate into account when propagating "possible changes".

   Is it worth switching from the current approach to the alternative? It's best
   to answer this question by benchmarking. This is not urgent but is worth
   documenting in the code. *)
let invalidate (dep_node : _ Dep_node.t) =
  match dep_node.state with
  | Cached | Out_of_date -> dep_node.state <- Not_cached
  | Not_cached -> ()
  | Restoring _ ->
    Code_error.raise
      "Node.invalidate called on a node in Restoring state"
      [ "dep_node", Dep_node.to_dyn_without_state dep_node ]
  | Computing _ ->
    Code_error.raise
      "Node.invalidate called on a node in Computing state"
      [ "dep_node", Dep_node.to_dyn_without_state dep_node ]
;;

module Stack_frame_with_state : sig
  type phase =
    | Restore_from_cache
    | Compute

  type t

  val to_dyn : t -> Dyn.t

  (* Create a new stack frame related to restoring or computing a [dep_node]. *)
  val create : dag_node:Lazy_dag_node.t -> dep_node:_ Dep_node.t -> t
  val dep_node : t -> Dep_node.packed
  val stack_frame : t -> Stack_frame.t
  val dag_node : t -> Dag.node
end = struct
  type phase =
    | Restore_from_cache
    | Compute

  type t =
    { dep_node : Dep_node.packed
    ; dag_node : Lazy_dag_node.t
    }

  let to_dyn t = Dep_node.Packed.to_dyn_without_state t.dep_node
  let create ~dag_node ~dep_node = { dep_node = Dep_node.T dep_node; dag_node }
  let dep_node t = t.dep_node
  let stack_frame t = Stack_frame.of_dep_node_packed t.dep_node
  let dag_node t = Lazy_dag_node.force t.dag_node ~dep_node:t.dep_node
end

module Call_stack = struct
  type entry =
    | Dep_node of Stack_frame_with_state.t
    | Custom of Custom_stack_frame.t

  type t = entry list

  (* The variable holding the call stack for the current context. *)
  let call_stack_var : t Fiber.Var.t = Fiber.Var.create []
  let get_call_stack () = Fiber.Var.get call_stack_var

  let entry_to_stack_frame = function
    | Dep_node frame -> Stack_frame_with_state.stack_frame frame
    | Custom frame -> Stack_frame.Custom frame
  ;;

  let get_call_stack_without_state () =
    get_call_stack () >>| List.map ~f:entry_to_stack_frame
  ;;

  let push_frame (frame : Stack_frame_with_state.t) f =
    (* Update the call-stack variable and run [f] (with implicit output forbidden) in a
       single effect, without reading the stack first or allocating a thunk per push. *)
    Fiber.Var.update_apply
      call_stack_var
      ~f:(fun stack -> Dep_node frame :: stack)
      Implicit_output.forbid
      f
  ;;

  let push_custom_frame (frame : Custom_stack_frame.t) f x =
    Fiber.Var.update_apply call_stack_var ~f:(fun stack -> Custom frame :: stack) f x
  ;;

  (* As soon as we hit a cycle error in the current run, we stop adding new edges to the
     cycle detection DAG. Calling [Dag.add_assuming_missing] after a cycle has been
     detected is unsafe: it can violate the DAG's internal invariants (and previously
     caused Dune to hang). This holds the first (and only) cycle error we hit in the
     current run; it is reset by [reset]. *)
  let cycle_error_in_the_current_run : Cycle_error.t option ref = ref None
  let reset_cycle_error_in_the_current_run () = cycle_error_in_the_current_run := None

  (* Reconstruct the full stack-frame cycle by interleaving the custom stack frames
     recorded on each DAG edge. [cycle] is in reverse dependency order ([v; ...; w]),
     so each adjacent pair [(curr, next)] corresponds to a DAG edge [next -> curr],
     and the closing edge is [v -> w] with [closing_frames]. *)
  let expand_cycle ~closing_frames (cycle : Dag.node list) : Stack_frame.t list =
    let push_rev_frames frames acc =
      List.fold_right frames ~init:acc ~f:(fun f acc -> Stack_frame.Custom f :: acc)
    in
    let rec loop acc = function
      | [] -> List.rev acc
      | [ last ] ->
        let acc = Stack_frame.of_dep_node_packed (Dag.value last).dep_node :: acc in
        List.rev (push_rev_frames closing_frames acc)
      | curr :: (next :: _ as rest) ->
        let acc = Stack_frame.of_dep_node_packed (Dag.value curr).dep_node :: acc in
        let edge_frames =
          Dag.Id.Map.find_exn (Dag.value next).children_added_to_dag (Dag.node_id curr)
        in
        loop (push_rev_frames edge_frames acc) rest
    in
    loop [] cycle
  ;;

  (* Add all edges leading from the root of the call stack to [dag_node] to the cycle
     detection DAG. *)
  let add_path_to ~dag_node : (unit, Cycle_error.t) result Fiber.t =
    let+ stack = get_call_stack () in
    (match !cycle_error_in_the_current_run with
     | Some _ ->
       (* We already hit a cycle in this run, so we must not touch the DAG again (see the
          comment on [cycle_error_in_the_current_run]). Report the first cycle below. *)
       ()
     | None ->
       let rec add_path_impl stack dag_node between edges_added =
         match stack with
         | [] -> Ok (), edges_added
         | Custom frame :: stack ->
           add_path_impl stack dag_node (frame :: between) edges_added
         | Dep_node frame :: stack ->
           let dag_node_id = Dag.node_id dag_node in
           let caller_dag_node = Stack_frame_with_state.dag_node frame in
           let caller_value = Dag.value caller_dag_node in
           let children_added_to_dag = caller_value.children_added_to_dag in
           (match Dag.Id.Map.mem children_added_to_dag dag_node_id with
            | true ->
              (* Here we know that the current [frame] has already been traversed in a
                 previous [add_path_to] call. Therefore, the DAG already contains all the
                 edges that we will discover by continuing the recursive traversal. We
                 might as well stop here and save time. *)
              Ok (), edges_added
            | false ->
              (match Dag.add_assuming_missing caller_dag_node dag_node with
               | exception Dag.Cycle cycle ->
                 Error (expand_cycle ~closing_frames:between cycle), edges_added
               | () ->
                 let edges_added = edges_added + 1 in
                 let not_traversed_before = Dag.Id.Map.is_empty children_added_to_dag in
                 caller_value.children_added_to_dag
                 <- Dag.Id.Map.set children_added_to_dag dag_node_id between;
                 (match not_traversed_before with
                  | true -> add_path_impl stack caller_dag_node [] edges_added
                  | false ->
                    (* Same optimisation as above: no need to traverse again. *)
                    Ok (), edges_added)))
       in
       let result, edges_added = add_path_impl stack dag_node [] 0 in
       Counter.add Metrics.Cycle_detection.edges edges_added;
       (match result with
        | Ok () -> ()
        | Error cycle_error -> cycle_error_in_the_current_run := Some cycle_error));
    match !cycle_error_in_the_current_run with
    | None -> Ok ()
    | Some cycle_error -> Error cycle_error
  ;;
end

(* This module contains the essence of our cycle detection algorithm. Briefly,
   the idea is as follows: whenever we are about to get blocked to wait for the
   result of a computation that is currently running, we add the current call
   stack to the cycle detection DAG. If this creates a cycle, we stop and report
   a "dependency cycle" error; otherwise, we proceed with the blocking.

   Below are some notes on how/why this algorithm works.

   By "computation" we mean execution of a "shared fiber", which we represent by
   a [Computation.t]. Computations can be in one of three states: not started,
   running, and finished. Multiple readers may want the result of a computation:
   the first reader "forces" its execution (moving it to the running state), and
   subsequent readers either get blocked if the computation is still running, or
   get the cached result if the computation has finished. Blocking can lead to a
   deadlock if there is a dependency cycle between different computations. We
   therefore need to check for cycles *before* getting blocked.

   One simple algorithm to check for cycles is to create a DAG node for every
   computation, and add a DAG edge whenever a computation would like to read the
   result of another computation. If adding an edge creates a cycle, then we
   stop and report an error instead of getting blocked and deadlocked.

   A simple optimisation is to skip adding an edge when reading the result of a
   computation that has already finished, since a computation can't finish if it
   participates in a dependency cycle.

   This algorithm is simple and it works, and Memo used it in the past. However,
   the resulting DAG was often large, and so cycle detection was taking ~35% of
   incremental zero rebuilds. As a further optimisation, we developed another
   algorithm described below.

   The DAG produced by the above algorithm can contain many uninteresting nodes
   and edges. For example, every node will have at least one incoming edge that
   is added when the corresponding computation was initially "forced". But these
   "forcing edges" cannot cause deadlocks by themselves because the fiber that
   forces a computation is not blocked, so it will keep making progress until it
   encounters a blocking edge.

   Here is an optimisation idea. Since blocking edges are the real cause of
   deadlocks, we will focus our attention on them: when we hit a blocking edge,
   we will add it to the DAG *along with the path that led us to it*. This path
   is readily available to us in the form of the call stack.

   Here is a proof sketch that this algorithm finds all possible cycles. We are
   going to make use of the following three observations:

   (1) If there is a cycle, it must contain at least one blocking edge.

   (2) Every path that we are going to add to the DAG will contain a sequence of
   forcing edges followed by one blocking edge.

   (3) Every node has at most one incoming forcing edge. In other words, forcing
   edges form a forest.

   Now consider a reachable cycle in our computation graph. It contains at least
   one blocking edge (1) and some number of forcing edges. All blocking edges of
   the cycle will be added to the DAG because our algorithm unconditionally adds
   them. What about the remaining forcing edges of the cycle? We claim that they
   must be added to the DAG together with the blocking edges, because they will
   be on the corresponding call stacks. This follows from (2) and (3): indeed,
   if a blocking edge is preceded by a sequence of forcing edges on the cycle,
   then there is only one possible call stack that contains that blocking edge
   and it must pass through that sequence of forcing edges. There is no freedom
   when we retrace the forcing edges back, since there is always at most one to
   choose from. Therefore, our algorithm will add all the edges of the cycle to
   the DAG: both blocking and forcing ones. *)
module Computation = struct
  include Computation0

  (* Each computation should be forced exactly once. Not forcing it will lead to
     a deadlock. Forcing it twice will lead to [Fiber.Ivar.fill] raising. *)
  let force { ivar; dag_node } ~dep_node fiber =
    let frame = Stack_frame_with_state.create ~dag_node ~dep_node in
    let* result = Call_stack.push_frame frame fiber in
    let+ () = Fiber.Ivar.maybe_fill ivar result in
    result
  ;;

  let read_but_first_check_for_cycles { ivar; dag_node } ~phase ~dep_node =
    match Fiber.Ivar.peek ivar with
    | Some res -> Fiber.return (Ok res)
    | None ->
      (match (phase : Stack_frame_with_state.phase) with
       | Restore_from_cache -> Counter.incr Metrics.Restore.blocked
       | Compute -> Counter.incr Metrics.Compute.blocked);
      let dag_node = Lazy_dag_node.force dag_node ~dep_node:(Dep_node.T dep_node) in
      Call_stack.add_path_to ~dag_node
      >>= (function
       | Ok () -> Fiber.Ivar.read ivar >>| Result.ok
       | Error _ as cycle_error -> Fiber.return cycle_error)
  ;;
end
