open Stdune

(** Minimal bindings for fsevents on macos.

    We only bind to the subset of fsevents relevant to dune. *)

val available : unit -> bool

module Dispatch_queue : sig
  type t

  val create : unit -> t
  val wait_until_stopped : t -> (unit, exn) result
end

module Event : sig
  (** file system event *)
  type t

  val to_dyn_raw : t -> Dyn.t
  val to_dyn : t -> Dyn.t

  (** [path t] returns the file path this event applies to *)
  val path : t -> string

  module Kind : sig
    type t =
      | Dir (** directory *)
      | File (** file event *)
      | Dir_and_descendants
      (** non-specific directory event. all descendants of this directory are
          invalidated *)
      | Symlink (** symbolic link event *)

    val to_dyn : t -> Dyn.t
  end

  (** [kind t] describes the [kind] of [path t] *)
  val kind : t -> Kind.t

  module Action : sig
    type t =
      | Create (* [path t] guaranteed to exist *)
      | Remove (* [path t] guaranteed to be absent *)
      | Modify (* [path t] guaranteed to exist *)
      | Rename
      | Unknown
      (** multiple actions merged into one by debouncing or an uninformative
          "rename". inspect the FS to see what happened *)

    val to_dyn : t -> Dyn.t
  end

  (** [action t] describes the action occurred to [path t] *)
  val action : t -> Action.t
end

(** the type of fsevents watcher *)
type t

(** [create ~paths ~latency ~f] create a new watcher watching [paths], with
    debouncing based on [latency]. [f] is called for every new event *)
val create : paths:string list -> latency:Time.Span.t -> f:(Event.t list -> unit) -> t

(** [start t dq] will start listening for fsevents. *)
val start : t -> Dispatch_queue.t -> unit

(** [stop t] stops listening to events. *)
val stop : t -> unit

(** [flush_sync t] flushes all pending events that might be held up by
    debouncing, blocking until the callback completes for all buffered events.
    Does nothing if [t] has already been stopped. *)
val flush_sync : t -> unit

(** Set a list of directories to ignore. A maximum of 8 directories may be
    specified *)
val set_exclusion_paths : t -> paths:string list -> unit
