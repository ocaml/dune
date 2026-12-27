(** This module is responsible for handling [diff]-related file promotions.

    See [Target_promotion] for the logic that handles promotion of rule targets. *)

open Import

module File : sig
  type t

  val compare : t -> t -> Ordering.t
  val source : t -> Path.Source.t
  val correction_file : t -> Path.t
  val in_staging_area : Path.Source.t -> Path.Build.t
end

type db

(** Promote all registered files if [!Clflags.auto_promote]. Otherwise dump the
    list of registered files to [_build/.to-promote]. *)
val finalize : unit -> unit

val clear_cache : unit -> unit

(** Whether the current build has registered promotions that have not been
    finalized yet. *)
val has_pending : unit -> bool

val load_db : unit -> db

type what =
  [ `File
  | `Directory
  ]

type op =
  | File of File.t
  | Create_directory of Path.Source.t
  | Delete of what * Path.Source.t

(** Return the deduplicated list of currently pending promotions, sorted by
    source path. Uses the in-memory database when the current build has
    pending promotions, and otherwise reads [_build/.to-promote]. *)
val pending : unit -> op list

type all =
  { present : File.t list
  ; missing : Path.Source.t list
  }

val partition_db : db -> Files_to_promote.t -> all

val promote_files_registered_in_last_run
  :  matching:Dune_rpc.Promote_targets.Matching.t
  -> Files_to_promote.t
  -> Path.Source.t list

(** Register an intermediate file to promote. The build path may point to the
    sandbox and the file will be moved to the staging area. *)
val register_intermediate
  :  [ `Copy | `Move ]
  -> source_file:Path.Source.t
  -> correction_file:Path.Build.t
  -> unit Fiber.t

val register_delete : [ `File | `Directory ] -> Path.Source.t -> unit Fiber.t
val register_create_directory : Path.Source.t -> unit Fiber.t
val collect : (unit -> 'a Fiber.t) -> ('a * op list) Fiber.t
val add_ops : op list -> unit
val attach_to_exn : exn -> op list -> unit
val replay_exn : exn -> unit
