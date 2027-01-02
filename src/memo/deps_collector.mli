open! Import
open Node

(** Collects the dependencies discovered by a running computation. Kept in fiber-local
    storage so that parallel branches can each collect into their own sub-collector. *)
type t

(** Enable or disable dependency collection globally. Disabling collection preserves the
    error boundaries around parallel evaluation. *)
val set_enabled : bool -> unit

val create : unit -> t

(** Run [f x] with [t] as the active collector. *)
val run_apply : t -> f:('b -> 'a Fiber.t) -> 'b -> 'a Fiber.t

(** The dependencies collected so far, as a series-parallel graph. *)
val get : t -> (Dep_node.packed, Custom_stack_frame.t) Deps.t

(** Run [f ()] inside a lightweight stack frame, recording any discovered dependencies
    annotated with [frame] in the active collector (if any). *)
val with_frame : Custom_stack_frame.t -> (unit -> 'a Fiber.t) -> 'a Fiber.t

(** Record a dependency on [dep_node] in the active collector, if there is one. *)
val add_dep_from_caller : ('i, 'o) Dep_node.t -> unit Fiber.t

val add_dep_from_caller_and_return : ('i, 'o) Dep_node.t -> 'a -> 'a Fiber.t

(** A way to run one parallel thread while collecting its dependencies separately. *)
type run_thread = { run : 'a 'b. f:('b -> 'a Fiber.t) -> 'b -> 'a Fiber.t } [@@unboxed]

(** Run [num_threads] parallel threads, recording their dependencies as a single parallel
    section in the active collector. [k] is called with [None] when [num_threads < 2] or
    when there is no active collector, in which case dependencies are collected
    sequentially. *)
val run_parallel : num_threads:int -> (run_thread option -> 'a Fiber.t) -> 'a Fiber.t

(** Like [run_parallel], but discover branches as [run] is called, without requiring
    their count in advance. *)
val run_parallel_dynamic : (run_thread option -> 'a Fiber.t) -> 'a Fiber.t
