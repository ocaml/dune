(** Storage for persistent workspace-local state. Values used by file-system
    memoization and the rule cache are serialized together so they can share
    structure. *)

open Import

val mark_dirty : unit -> unit
val is_dirty : unit -> bool

module Dir_contents : sig
  type t =
    { files : Filename.Array.Set.t
    ; dirs : Filename.Array.Set.t
    ; rest : File_kind.t Filename.Array.Map.t
    }
end

module Fs_memo : sig
  module Stats : sig
    type t

    val create
      :  mtime:Time.t
      -> ctime:Time.t
      -> size:int
      -> perm:Unix.file_perm
      -> dev:int
      -> ino:int
      -> t

    val equal_fields
      :  t
      -> mtime:Time.t
      -> ctime:Time.t
      -> size:int
      -> perm:Unix.file_perm
      -> dev:int
      -> ino:int
      -> bool

    val mtime : t -> Time.t
    val ctime : t -> Time.t
    val size : t -> int
    val perm : t -> Unix.file_perm
    val dev : t -> int
    val ino : t -> int
    val repr : t Repr.t
  end

  type 'a file =
    { mutable contents : 'a
    ; mutable stats : Stats.t
    ; mutable stats_checked : int
    }

  type t =
    { mutable checked_key : int
    ; mutable max_timestamp : Time.t
    ; table : Digest.t file Path.Table.t
    ; dir_contents : Dir_contents.t file Path.Table.t
    }
end

module Source_file_copy : sig
  type t =
    { src : Path.Source.t
    ; mutable src_stats : Fs_memo.Stats.t option
    ; dst_stats : Fs_memo.Stats.t
    ; dst_digest : Digest.t
    ; generation : int
    }
end

module Rule_cache : sig
  module Entry : sig
    type t =
      { rule_digest : Digest.t
      ; dynamic_deps_stages : (Dep.Set.t * Digest.t) list
      ; targets_digest : Digest.t
      ; produced_targets : Digest.t Targets.Produced.t
      ; generation : int
      }
  end

  (* [rules] is keyed by the first target of the rule. *)
  type t =
    { rules : Entry.t Path.Build.Table.t
    ; digests : Entry.t Path.Build.Table.t
    }
end

val file : Path.t
val fs_memo : unit -> Fs_memo.t
val rule_cache : unit -> Rule_cache.t
val source_file_copies : unit -> Source_file_copy.t Path.Build.Table.t

(** Monotonic generation counter incremented by {!invalidate_subtree}. *)
val subtree_generation : unit -> int

(** Mark [root] and all its descendants as invalidated for entries recorded
    before the new generation. *)
val invalidate_subtree : Path.Build.t -> unit

(** A cached entry at [path] is valid iff its [generation] is at least the
    invalidation generation of [path] and all of its ancestors. *)
val is_generation_valid : Path.Build.t -> generation:int -> bool

val loaded_from_disk : unit -> bool
val at_exit : At_exit.t
val load_fs_memo : unit -> Fs_memo.t option
