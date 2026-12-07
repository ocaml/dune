(** Workspace-local and shared caches for rules. *)

open Import

(** The workspace-local cache consists of two components:

    - Build artifacts currently available in the build directory.

    - The rule records in the workspace cache [_build/.db], which map rule
      digests to their target digests.

    These records make it possible to decide if the build directory contains up
    to date results for a given rule. *)
module Workspace_local : sig
  (** Check if the workspace-local cache contains up-to-date results for a rule
      using the information stored in the rule database. *)
  val lookup
    :  always_rerun:bool
    -> rule_digest:Digest.t
    -> targets:Targets.Validated.t
    -> env:Env.t
    -> build_deps:(Dep.Set.t -> Dep.Facts.t Memo.t)
    -> Digest.t Targets.Produced.t option Fiber.t

  (** Add a new record to the rule database. Each target comes with its stats,
      taken before computing its digest. *)
  val store
    :  targets:(Digest.t * Stat.t) Targets.Produced.t
    -> head_target:Path.Build.t
    -> rule_digest:Digest.t
    -> dynamic_deps_stages:(Dep.Set.t * Digest.t) list
    -> targets_digest:Digest.t
    -> unit

  module Dep_check : sig
    type t =
      | Unchanged
      | Changed
      | Not_recorded
      (** Neither a recorded target nor a recorded source file, for instance a
          directory target. *)
  end

  (** Whether a dependency still has the content of the digest recorded for it
      in the workspace cache. *)
  val check_dep : Path.t -> Dep_check.t

  val remove : Targets.Validated.t -> unit
  val remove_target : Path.Build.t -> unit

  (** Invalidate cached digests for the subtree, then delete it from disk. *)
  val delete_subtree : Path.Build.t -> unit
end
