(** Shared s-expressions and RPC declarations for rule plugins. *)

module Loc = Stdune.Loc
module Sexp = Stdune.Dune_sexp

module Path : sig
  module Filename : sig
    type t = Stdune.Filename.t

    val of_string : string -> t option
    val of_string_exn : string -> t
    val to_string : t -> string
    val equal : t -> t -> bool
    val compare : t -> t -> int
    val remove_extension : t -> t
    val check_suffix : t -> string -> bool
    val sexp : t Stdune.Conv.value
  end

  type t = Stdune.Path.Source.t

  val root : t
  val is_root : t -> bool
  val parent : t -> t option
  val basename : t -> Filename.t option
  val relative : t -> string -> t option
  val relative_exn : t -> string -> t
  val relative_filename : t -> Filename.t -> t
  val to_string : t -> string
  val reach : t -> from:t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int
  val sexp : t Stdune.Conv.value
end

(** Locations are omitted on the wire and decoded as [Stdune.Loc.none]. *)
val sexp : Sexp.t Stdune.Conv.value

(** Locations are preserved on the wire. *)
val ast : Sexp.Ast.t Stdune.Conv.value

module Invocation_id : sig
  type t

  val of_int : int -> t
  val to_int : t -> int
  val equal : t -> t -> bool
  val hash : t -> int
  val repr : t Stdune.Repr.t
  val to_dyn : t -> Dyn.t
  val sexp : t Stdune.Conv.value
end

module Request : sig
  type t =
    { id : Invocation_id.t
    ; dir : Path.t
    ; project_root : Path.t
    ; loc : Loc.t
    ; arguments : Sexp.Ast.t list
    }

  val decode : 'a Sexp.Decoder.t -> loc:Loc.t -> Sexp.Ast.t list -> 'a
  val sexp : t Stdune.Conv.value
end

module Query : sig
  module Dir_contents : sig
    type t =
      { files : Path.Filename.t list
      ; sub_dirs : Path.Filename.t list
      }

    val sexp : t Stdune.Conv.value
  end

  type t =
    | Directory
    | Profile
    | Project_root
    | Ocaml_config of string
    | File_exists of Path.t
    | Dir_exists of Path.t
    | File_contents of Path.t
    | Read_dir of Path.t

  val sexp : t Stdune.Conv.value

  module Response : sig
    type t =
      | Directory of Path.t
      | Profile of string
      | Project_root of Path.t
      | Ocaml_config of string option
      | File_exists of bool
      | Dir_exists of bool
      | File_contents of string option
      | Read_dir of Dir_contents.t option

    val sexp : t Stdune.Conv.value
  end

  module Request : sig
    type query := t

    type t =
      { id : Invocation_id.t
      ; queries : query list
      }

    val sexp : t Stdune.Conv.value
  end
end

val instance_id_env_var : string
val where_from_env : unit -> Where.t
val user_error : loc:Loc.t -> string -> _
val user_error_of_exn : exn -> Stdune.User_message.t option
val user_message_to_string : Stdune.User_message.t -> string

val load_rules
  : (Request.t, (Sexp.t list, Stdune.User_message.t) result) Types.Decl.Request.t

val query : (Query.Request.t, Query.Response.t list) Types.Decl.Request.t
