(** This module ensures that one merlin configuration file is generated for each
    stanza. Each of these configuration files is accompanied by a merlin exist
    file. Each configuration file contains the information needed for every
    module involved in the stanza. The [Processed.t] type represents the loaded
    Merlin configuration, indexed by source file, while [Merlin.t] represents
    raw information coming from the build system. *)

open Import

(** Type of "unprocessed" merlin information *)
type t

module Processed : sig
  (** Type of "processed" merlin information *)
  type t

  type output_format =
    [ `Text
    | `Json
    ]

  val to_dyn : t -> Dyn.t

  module Pp_kind : sig
    type t =
      | Pp
      | Ppx
  end

  type pp_flag

  val pp_kind : pp_flag -> Pp_kind.t
  val pp_args : pp_flag -> string
  val load_file : Path.t -> (t, string) result

  type file_configuration =
    { mode : Compilation_mode.t
    ; is_default : bool
    ; kind : Ml_kind.t
    ; counterpart : Path.t option
    ; directives : Sexp.t
    }

  (** [print_file path] reads the configuration at path [path] and print it as a
      s-expression *)
  val print_file : Path.t -> unit

  val print_files : output_format -> Path.t list -> unit

  (** [print_generic_dot_merlin paths] will merge the given configurations and
      print the resulting configuration in dot-merlin syntax. *)
  val print_generic_dot_merlin : Path.t list -> unit

  type file

  (** Create once per request to share copy lookup across configurations.
      A build may change the mappings between requests. *)
  val file : Path.Build.t -> file

  val get : t -> file:file -> Sexp.t option

  (** Unlike [get], this omits matches whose source kind or copy destination is
      ambiguous. Counterparts refer only to files present in the source tree. *)
  val configurations : t -> file:file -> file_configuration Nonempty_list.t option
end

val make
  :  compile_info:Lib.Compile.t
  -> requires_compile:Lib.t list Resolve.Memo.t
  -> requires_hidden:Lib.t list Resolve.Memo.t
  -> stdlib_dir:Path.t
  -> flags:Ocaml_flags.t
  -> preprocess:
       Preprocess.Without_instrumentation.t Preprocess.t Module_reference.Per_item.t
  -> preprocessor_deps:Dep_conf.t list
  -> libname:Lib_name.Local.t option
  -> modules:Modules.With_vlib.t
  -> obj_dir:Path.Build.t Obj_dir.t
  -> dialects:Dialect.DB.t
  -> ident:Merlin_ident.t
  -> for_:Compilation_mode.t
  -> parameters:Module_name.t list Resolve.t
       (** The `parameters` argument takes the list of parameters from the
       compilation context and stores it in the form of `["-parameter"; "P1";
       "-parameter"; "P2"]` where P1 and P2 are the parameters. *)
  -> t

type group

val group : default:t -> alternatives:t list -> group
val more_src_dirs : Dir_contents.t -> source_dirs:Path.Source.t list -> Path.Source.t list

(** Add rules for generating the merlin configuration of a specific stanza
    identified by [ident] in a directory *)
val add_rules
  :  Super_context.t
  -> dir:Path.Build.t
  -> more_src_dirs:Path.Source.t list
  -> expander:Expander.t
  -> group
  -> unit Memo.t

val pp_config
  :  t
  -> Context.t
  -> expander:Expander.t
  -> Processed.pp_flag option Module_reference.Per_item.t Action_builder.t
