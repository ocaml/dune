open Import

(** Fetch remote sources from the revision store or http.
    Note: this module does not handle source on local disk *)

val context : Build_context.t

module Kind : sig
  type t =
    | File
    | Dir
end

(** [fetch ~dir ~target kind source] copies [source] to [target]. Remote sources
    are first downloaded to [dir], by the rules of [gen_rules] when it is the
    root of [context] and by the ones of [tool_sources_rules] otherwise. *)
val fetch
  :  dir:Path.Build.t
  -> target:Path.Build.t
  -> Kind.t
  -> Dune_pkg.Source.t
  -> Action.Full.t With_targets.t

(** Rules downloading to [dir] the remote sources of a tool's lock directory.
    They are separate from the project's, so that fetching one never solves the
    other. *)
val tool_sources_rules : dir:Path.Build.t -> Dune_pkg.Lock_dir.t -> unit Memo.t

val gen_rules : string list -> Build_config.Gen_rules.t Memo.t
