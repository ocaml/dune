open Import

module Pp_kind : sig
  type t =
    | Pp
    | Ppx

  val to_flag : t -> string
end

type pp_flag =
  { flag : Pp_kind.t
  ; args : string
  }

val pp_flag_repr : pp_flag Repr.t

module Context_info : sig
  type t =
    { ocaml_stdlib_dir : Path.t option
    ; melange_stdlib_dir : Path.t option
    ; use_hidden_includes : bool
    }

  val digest : Digest.Manual.t -> t -> unit
end

module Dialect_info : sig
  type t =
    { extensions : string option Ml_kind.Dict.t list
    ; readers : string Nonempty_list.t String.Map.t
    }

  val digest : Digest.Manual.t -> t -> unit
end

module Lib_entry : sig
  type t =
    { public_obj_dir : Path.t
    ; cmt_dir : Path.t option
    ; src_dirs : Path.t list
    ; requires : string list
    }

  val digest : Digest.Manual.t -> t -> unit
end

module Source : sig
  type t =
    { path : Path.Build.t
    ; kind : Ml_kind.t
    }
end

module Module_entry : sig
  type t =
    { opens : Module_name.t list
    ; module_path : Module_name.Path.t
    ; unit_name : string
    ; sources : Source.t list
    }
end

module Stanza_entry : sig
  type t =
    { for_ : Compilation_mode.t
    ; project_root : Path.Source.t
    ; obj_dir : Path.t
    ; more_src_dirs : Path.Source.t list
    ; direct_requires : string list
    ; implicit_transitive_deps : Dune_project.Implicit_transitive_deps.t
    ; flags : string list
    ; parameters : Module_name.t list
    ; pp_config : pp_flag option Module_reference.Per_item.t
    ; pp_deps : Path.Set.t option
    ; modules : Module_entry.t list
    }
end

module Stanza : sig
  type t = Stanza_entry.t Nonempty_list.t

  val digest : Digest.Manual.t -> t -> unit
end

module Resolved_entry : sig
  type t =
    { stanza : Stanza_entry.t
    ; context : Context_info.t
    ; indexes : Path.t list
    ; dialects : Dialect_info.t
    ; compile_libs : Lib_entry.t list
    ; hidden_libs : Lib_entry.t list
    }
end

module Resolved : sig
  type t = Resolved_entry.t Nonempty_list.t
end

module Stats : sig
  type t =
    { contexts : int
    ; indexes : int
    ; dialects : int
    ; libs : int
    ; stanzas : int
    }

  val to_dyn : t -> Dyn.t
end

type rw
type ro

val default_dir : unit -> Path.t
val open_rw : dir:Path.t -> rw
val close_rw : rw -> unit
val default_rw : unit -> rw

(** Open an existing database read-only. Returns [Ok None] if the database does
    not exist yet, or [Error msg] if its schema version is incompatible. *)
val open_ro : dir:Path.t -> (ro option, string) result

val close_ro : ro -> unit

val write_project
  :  rw
  -> ctx:Context_name.t
  -> mode:Compilation_mode.t
  -> project_root:Path.Source.t
  -> context_info:Context_info.t
  -> indexes:Path.t list
  -> dialects:Dialect_info.t
  -> unit

val write_stanza
  :  rw
  -> ctx:Context_name.t
  -> dir:Path.Source.t
  -> ident:string
  -> melange_stdlib_dir:Path.t option
  -> libs:(Compilation_mode.t * string * Lib_entry.t) list
  -> stanza:Stanza.t
  -> unit

val read_dir
  :  ro
  -> ctx:Context_name.t
  -> dir:Path.Source.t
  -> ((string * Resolved.t) list, string) result

val read_stanza
  :  ro
  -> ctx:Context_name.t
  -> dir:Path.Source.t
  -> ident:string
  -> (Resolved.t option, string) result

val stats : ro -> Stats.t
val last_txnid : ro -> int
