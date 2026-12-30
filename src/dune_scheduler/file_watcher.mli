open Stdune

type t

(** Standard path exclusions used by the file watcher. *)
val standard_watch_exclusions : string list

(** Whether the file watcher ignores directory entries (files or directories)
    with this name. *)
val is_excluded_name : string -> bool

(** Whether the file watcher treats this directory entry name as a temporary
    file or directory (excluding VCS and package-manager directories). *)
val is_temp_name : string -> bool

(** Create a new file watcher. *)
val create
  :  ?fsevents_debounce:Time.Span.t
  -> watch_exclusions:string list
  -> event_queue:Event.Queue.t
  -> unit
  -> t

val close : t -> unit
val read : t -> Event.File_watcher_event.t list option Fiber.t

module Sync : sig
  type t

  val await : t -> unit Fiber.t
end

val start_sync : t -> Sync.t

(** Retry the sync if its current attempt has expired. [`Wait_for delay]
    requests another check after [delay]. [`Finished] means no further retries
    are needed; [Sync.await] provides the sync's success or failure. *)
val retry_sync : t -> Sync.t -> [ `Finished | `Wait_for of Time.Span.t ] Fiber.t

(** Flush buffered events from all non-sync watcher streams (currently macOS
    FSEvents streams, which are independent of the sync stream and each carry
    their own latency window) and wait until they have been read by the
    consumer. *)
val flush_streams : t -> thread_pool:Thread_pool.t Lazy.t -> unit Fiber.t

(** Child processes owned by the file watcher. *)
val child_pids : t -> Pid.t option

val shutdown : t -> unit

(** [add_watch t dir] reports changes to [dir] and its direct children.

    If [dir] is not a directory yet, changes are reported once it becomes
    one. *)
val add_watch : t -> Path.t -> unit
