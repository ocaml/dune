open Import
module Pin_stanza := Pin_stanza
module Execution_parameters := Dune_engine.Execution_parameters

module Implicit_transitive_deps : sig
  type t =
    | Enabled
    | Disabled
    | Disabled_with_hidden_includes

  val to_bool : t -> bool
end

(** Paths in context. The directories of a project, and of its packages, are
    [Path.Local.t] paths "in context": relative to the root of a build
    context ([_build/<context>]), and the same in every context. A workspace
    directory [src/foo] is [src/foo], which is also its path in the workspace. A
    directory of a project mounted from a locked package is [.pkg/<name>/...],
    which has no workspace path.

    - [Path.Build.append_local] gives the build directory of a given context,
      and [dir_in_context] goes back.
    - [Path.Source.of_local] is only valid for a project known to be in the
      workspace.
    - Messages use [display_path], never the path in context itself. *)
type t

val to_dyn : t -> Dyn.t
val packages : t -> Package.t Package.Name.Map.t

(** [dir] is in context. *)
val exclusive_package : t -> dir:Path.Local.t -> Package_id.t option

val name : t -> Dune_project_name.t

(** The project's name for messages. A project without a name is named by its
    directory, where [display_path] places it. *)
val name_hum : t -> string

val version : t -> Package_version.t option

(** The project's directory, in context. Whether its files are in the
    workspace is for the source tree to say. *)
val root : t -> Path.Local.t

(** Where a directory of the project (in context) is, for error messages: a
    workspace path, or a build path for a project mounted from a locked
    package. The source tree that loaded the project decides, through
    [display_dir]. *)
val display_path : t -> Path.Local.t -> Path.t

(** A build directory's path in context: [_build/<context>/d] gives [d]. *)
val dir_in_context : Path.Build.t -> Path.Local.t

(** Whether the build directory [dir] is the root of the project in its
    context. *)
val is_root : t -> dir:Path.Build.t -> bool

(** [dir] is in context. *)
val stanza_parser : t -> dir:Path.Local.t -> Stanza.t list Decoder.t

val generate_opam_files : t -> bool
val set_generate_opam_files : bool -> t -> t
val generate_compile_commands : t -> bool

(** The option [use_standard_c_and_cxx_flags] enables the automatic addition of
    flags necessary to build c++ files with the active C compiler. It also
    disables the automatic addition of C flags from [ocamlc -config] to the
    compiler command line when building C stubs. *)
val use_standard_c_and_cxx_flags : t -> bool option

val dialects : t -> Dialect.DB.t
val explicit_js_mode : t -> bool
val format_config : t -> Format_config.t
val format_generated_corrections : t -> bool
val subst_config : t -> Loc.t * Toggle.t
val equal : t -> t -> bool
val hash : t -> int

(** Return the path of the project file, in context. *)
val file : t -> Path.Local.t option

module Lang : sig
  (** [register id stanzas_parser] register a new language. Users will select
      this language by writing:

      {[
        (lang <name> <version>)
      ]}

      as the first line of their [dune-project] file. [stanza_parsers] defines
      what stanzas the user can write in [dune] files. *)

  val register : Syntax.t -> Stanza.Parser.t list -> unit

  module Instance : sig
    type t
  end
end

val workspace_instance : syntax:Syntax.t -> version:Syntax.Version.t -> Lang.Instance.t

module Extension : sig
  type 'a t

  (** [register id parser] registers a new extension. Users will enable this
      extension by writing:

      {[
        (using <name> <version> <args>)
      ]}

      in their [dune-project] file. [parser] is used to describe what [<args>]
      might be. *)
  val register
    :  Syntax.t
    -> ('a * Stanza.Parser.t list) Decoder.t
    -> ('a -> Dyn.t)
    -> 'a t

  (** A simple version where the arguments are not used through
      [find_extension_args]. *)
  val register_simple : Syntax.t -> Stanza.Parser.t list Decoder.t -> unit

  (** Register experimental extensions that were deleted *)
  val register_deleted
    :  name:Syntax.Name.t
    -> ?hints:User_message.Style.t Pp.t list
    -> deleted_in:Syntax.Version.t
    -> unit
    -> unit

  (** An instantiated extension with captured arguments *)
  type instance

  val parse_extensions
    :  lang_version:Syntax.Version.t
    -> (instance Syntax.Name.Map.t * instance list) Decoder.fields_parser
end

(** Interpret extensions and build parsing context. Returns the parsing context,
    stanza parser, and extension arguments. *)
val interpret_lang_and_extensions
  :  lang:Lang.Instance.t
  -> explicit_extensions:Extension.instance list
  -> Univ_map.t * Stanza.t list Decoder.t * Univ_map.t

(** Create an anonymous project at the given directory

    Optional arguments:

    - [info] defaults to the empty package info
    - [package] defaults to the empty map of packages *)
val anonymous
  :  dir:Path.Local.t
  -> display_dir:Path.t
  -> Package_info.t
  -> Package.t Package.Name.Map.t
  -> t

(** "dune-project" *)
val filename : Filename.t

(** Default language version to use for projects that don't have a
    [dune-project] file. The default value is the latest version of the dune
    language. *)
val default_dune_language_version : Syntax.Version.t ref

val get_exn : unit -> (t, 'k) Decoder.parser
val get : unit -> (t option, 'k) Decoder.parser
val find_extension_version : t -> Syntax.t -> Syntax.Version.t option
val is_extension_set : t -> 'a Extension.t -> bool
val set_parsing_context : t -> 'a Decoder.t -> 'a Decoder.t
val implicit_transitive_deps : t -> Ocaml.Version.t -> Implicit_transitive_deps.t
val dune_version : t -> Syntax.Version.t
val wrapped_executables : t -> bool
val executables_implicit_empty_intf : t -> bool
val accept_alternative_dune_file_name : t -> bool
val strict_package_deps : t -> bool
val cram : t -> bool
val info : t -> Package_info.t
val warnings : t -> Warning.Settings.t
val pins : t -> Pin_stanza.Project.t

(** Update the execution parameters according to the [dune-project] file.
    [project_root] is the project's root in the current build context. *)
val update_execution_parameters
  :  t
  -> project_root:Path.Build.t
  -> Execution_parameters.t
  -> Execution_parameters.t

val encode : t -> Dune_sexp.t list
val dune_site_extension : unit Extension.t
val opam_file_location : t -> [ `Relative_to_project | `Inside_opam_directory ]
val allow_approximate_merlin : t -> Loc.t option
val filter_packages : t -> f:(Package.Name.t -> bool) -> t
val set_package_version : t -> package:Package.Name.t -> version:Package_version.t -> t
val including_hidden_packages : t -> Package.t Package.Name.Map.t

module Melange_syntax : sig
  val name : Syntax.Name.t
end

(** Load a project description from the following directory. [files] is the set
    of files in this directory.

    If [infer_from_opam_files] is true and the directory contains no
    [dune-project] file but contains at least one [<package>.opam] files, then a
    project description is inferred from the opam files. *)

val load
  :  dir:Path.Source.t
  -> files:Filename.Array.Set.t
  -> infer_from_opam_files:bool
  -> load_opam_file_with_contents:
       (contents:string -> dir:Path.Local.t -> Path.t -> Package_name.t -> Package.t)
  -> t option Memo.t

(** [dir] is in context. [display_dir] is where [dir] is, for error messages.
    [read] and the [~dir] of [load_opam_file_with_contents] take paths in
    context; the opam file's own path is its display path. *)
val gen_load
  :  read:(Path.Local.t -> string Memo.t)
  -> dir:Path.Local.t
  -> display_dir:Path.t
  -> files:Filename.Array.Set.t
  -> infer_from_opam_files:bool
  -> load_opam_file_with_contents:
       (contents:string -> dir:Path.Local.t -> Path.t -> Package_name.t -> Package.t)
  -> t option Memo.t
