(** Initialize dune components *)

open Import

(** The context in which the initialization is executed *)
module Init_context : sig
  open Dune_config_file

  type t =
    { dir : Path.Source.t
    ; project : Dune_project.t
    ; defaults : Dune_config.Project_defaults.t
    }

  val make : string option -> Dune_config.Project_defaults.t -> t Memo.t
end

module Public_name : sig
  type t

  val to_string : t -> string
  val of_string_user_error : Loc.t * string -> (t, User_message.t) result
  val of_name_exn : Dune_lang.Atom.t -> t
end

val check_module_name : Dune_lang.Atom.t -> unit

(** The common options shared by all components *)
module Options : sig
  type t =
    { name : Dune_lang.Atom.t
    ; public : Public_name.t option
    ; libraries : Dune_lang.Atom.t list
    ; pps : Dune_lang.Atom.t list
    }
end

(** Determines whether this is a library project or an executable project *)
module Template : sig
  type t =
    | Exec
    | Lib

  val commands : (string * t) list
end

(** The package manager used for a project *)
module Pkg : sig
  type t =
    | Opam
    | Esy

  val commands : (string * t) list
end

val init_executable : Init_context.t -> Options.t -> unit
val init_library : Init_context.t -> Options.t -> inline_tests:bool -> unit
val init_test : Init_context.t -> Options.t -> unit

val init_project
  :  Init_context.t
  -> Options.t
  -> template:Template.t
  -> inline_tests:bool
  -> pkg:Pkg.t
  -> unit
