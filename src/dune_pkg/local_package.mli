open Import

module Origin : sig
  type t =
    | Opam_file
    | Pin_stanza
end

type pin =
  { loc : Loc.t
  ; version : Package_version.t
  ; url : Loc.t * OpamUrl.t
  ; name : Package_name.t
  ; origin : Origin.t
  }

type pins = pin Package_name.Map.t

(** Describe the commands to execute from the source. [Assume_defaults] means
    that no opam file is available and dune will use [dune] to build the
    package. [Opam_file { build ; install }]  describe where there is an opam
    file from which we extract the build and the install command. Note that
    both of them can be empty. *)
type command_source =
  | Assume_defaults
  | Opam_file of
      { build : OpamTypes.command list
      ; install : OpamTypes.command list
      }

(** Information about a local package that's relevant for package management.
    This is intended to represent local packages defined in a dune-project file
    (rather than packages in a lockdir). This is distinct from a
    [Dune_rules.Package.t] in that it's only intended to represent local
    packages. The "dune_pkg" library can't depend on "dune_rules" to avoid a
    circular dependency so this type is defined here so "dune_pkg" has a type
    it can use to represent local packages. *)
type t =
  { name : Package_name.t
  ; version : Package_version.t
  ; dependencies : Dependency_formula.t
  ; conflicts : Package_dependency.t list
  ; conflict_class : Package_name.t list
  ; depopts : Package_dependency.t list
  ; pins : pins
  ; loc : Loc.t
  ; command_source : command_source
  }

module Dependency_hash : sig
  type t

  val equal : t -> t -> bool
  val to_dyn : t -> Dyn.t
  val to_string : t -> string
  val encode : t Encoder.t
  val decode : t Decoder.t
  val of_dependency_formula : Dependency_formula.t -> t option
end

(** [to_opam_file t] returns an [OpamFile.OPAM.t] whose fields are based on the
    fields of [t]. Note that this does not actually create a corresponding file
    on disk. *)
val to_opam_file : t -> OpamFile.OPAM.t

val non_local_dependencies : t list -> Dependency_formula.t

(** The [<package>.opam.template] file of a package whose opam file is
    generated. *)
val template_file : Dune_lang.Package.t -> Path.Source.t option

(** [of_package project pkg ~template] where [template] is [template_file pkg]
    and its contents, if that file exists. A package with a template is read
    from the opam file that would be generated for it. *)
val of_package
  :  Dune_lang.Dune_project.t
  -> Dune_lang.Package.t
  -> template:(Path.Source.t * string) option
  -> t
