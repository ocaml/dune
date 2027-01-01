(** Workspaces definitions *)

open Import
module Ordered_set_lang := Dune_lang.Ordered_set_lang
module Dune_env := Dune_lang.Dune_env
module Pin_stanza := Dune_lang.Pin_stanza
module Lib_name := Dune_lang.Lib_name

module Lock_dir : sig
  (** A lock directory, either implicit or parsed from a "lock_dir" stanza. *)
  type t =
    { loc : Loc.t
    ; path : Path.Source.t
      (** The path of the lock directory. It may not exist, in which case Dune
          generates the lock directory. *)
    ; version_preference : Dune_pkg.Version_preference.t option
    ; solver_env : Dune_pkg.Solver_env.Variables.t option (** The "solver_env" stanza. *)
    ; qualifiers : bool option Dune_pkg.Solver_env.Qualifiers.t
      (** The "with-dev-setup", "with-doc" and "with-test" stanzas. *)
    ; unset_solver_vars : Dune_lang.Package_variable_name.Set.t option
      (** The "unset_solver_vars" stanza. *)
    ; repositories : (Loc.t * Dune_pkg.Pkg_workspace.Repository.Name.t) list option
      (** The "repositories" field, see [repositories] below. *)
    ; constraints : Dune_lang.Package_dependency.t list
    ; pins : (Loc.t * string) list
    ; depopts : (Loc.t * Package.Name.t) list
    ; solve_for_platforms : Dune_pkg.Solver_env.Variables.t list option
    }

  val equal : t -> t -> bool
  val to_dyn : t -> Dyn.t

  (** The configuration of an empty "lock_dir" stanza. *)
  val default : loc:Loc.t -> dir:Path.Source.t -> t

  (** The location of the lock directory on disk. Tool lock directories are
      under the build directory, outside the source tree. *)
  val path : t -> Path.t

  (** The repositories to solve from: the default ones if there is no
      "repositories" field. *)
  val repositories : t -> (Loc.t * Dune_pkg.Pkg_workspace.Repository.Name.t) list

  (** [combined_solver_env t ~dune_version ~current_system] combines
      [current_system] with the solver environment set by the lock directory
      [t], if any. See [Dune_pkg.Solver_env.combine]. *)
  val combined_solver_env
    :  t option
    -> dune_version:Dune_lang.Syntax.Version.t
    -> current_system:Dune_pkg.Solver_env.Variables.t option
    -> Dune_pkg.Solver_env.t
end

module Tool_group : sig
  (** A group that inherits from a context is solved on top of that context's
      lock directory and is only usable from that context. [shared_packages]
      names the context's packages (with their dependencies) that must be
      reused; [None] means reuse where possible. The list is never empty:
      an empty field is rejected when decoding. *)
  type inherit_ =
    { context : Loc.t * Context_name.t
    ; shared_packages : (Loc.t * Package.Name.t) list option
    }

  type lock_dir =
    | Lock_dir of Lock_dir.t
    | Inherit of inherit_

  type tool =
    { dependency : Dune_lang.Package_dependency.t
    ; executables : (Loc.t * string) list (** The executables the tool provides. *)
    }

  type t =
    { loc : Loc.t
    ; name : name (** The name of the tool. *)
    ; tools : (Loc.t * tool) list
    ; lock_dir : lock_dir
    }

  and name =
    { implicit : bool
      (** Whether the name was explicitely set via a "name" field.  Anonymous tool group
          must contain a single tool and implicitly take its name. *)
    ; loc : Loc.t (** Location of the name definition, implicit or explicit. *)
    ; name : Dune_pkg.Tool_name.t (** Name. *)
    }

  val equal : t -> t -> bool
  val to_dyn : t -> Dyn.t

  (** The group's [name]. *)
  val name : t -> Dune_pkg.Tool_name.t

  (** Whether the tools of the group can be used from the given context: a
      group that inherits a context is only usable from that context. *)
  val usable_from : t -> Context_name.t -> bool
end

module Lock_dir_selection : sig
  (** A DSL for selecting a lockdir either by literally naming it or using a
      cond expression to select a lockdir based on blangs *)
  type t

  val eval
    :  t
    -> dir:Path.Source.t
    -> f:Value.t list Memo.t String_with_vars.expander
    -> Path.Source.t Memo.t
end

module Context : sig
  module Target : sig
    type named =
      { name : Context_name.t
      ; target_exec : (string * string list) option
      }

    type t =
      | Native
      | Named of named

    val equal : t -> t -> bool
  end

  module Merlin : sig
    type t =
      | Selected
      | Rules_only
      | Not_selected

    val equal : t -> t -> bool
    val to_dyn : t -> Dyn.t
  end

  module Cms_cmt_dependency : sig
    type t =
      | No_dependency
      | Depends_on_cms
      | Depends_on_cmt

    val equal : t -> t -> bool
    val to_dyn : t -> Dyn.t
  end

  module Common : sig
    type t =
      { loc : Loc.t
      ; profile : Profile.t
      ; targets : Target.t list
      ; env : Dune_env.t option
      ; toolchain : Context_name.t option
      ; name : Context_name.t
      ; host_context : Context_name.t option
      ; paths : (string * Ordered_set_lang.t) list
      ; dynamically_linked_foreign_archives : bool
        (** By default Dune builds and installs dynamically linked foreign
            archives (usually named [dll*.so]). It is possible to disable
            this by setting [disable_dynamically_linked_foreign_archives] to
            [true] in the workspace file, in which case bytecode executables
            will be built with all foreign archives statically linked into
            the runtime system. *)
      ; instrument_with : Lib_name.t list
      ; merlin : Merlin.t
      ; cms_cmt_dependency : Cms_cmt_dependency.t
      }
  end

  module Opam : sig
    type t =
      { base : Common.t
        (** Either a switch name or a path to a local switch. This argument
          is left opaque as we leave to opam to interpret it. *)
      ; switch : Opam_switch.t
      }
  end

  module Default : sig
    type t =
      { base : Common.t
      ; lock_dir : Lock_dir_selection.t option
      }
  end

  type t =
    | Default of Default.t
    | Opam of Opam.t

  val loc : t -> Loc.t
  val name : t -> Context_name.t
  val env : t -> Dune_env.t option
  val host_context : t -> Context_name.t option
  val to_dyn : t -> Dyn.t
  val base : t -> Common.t
end

(** Representation of a workspace. The list of context is topologically sorted,
    i.e. a context always comes before the contexts where it is used as host
    context.

    The various field aggregate all of, by order of precedence:

    - the command line arguments
    - the contents of the workspace file
    - the contents of the user configuration file
    - the default values *)
type t = private
  { merlin_context : Context_name.t option
  ; contexts : Context.t list
  ; env : Dune_env.t option
  ; config : Dune_config.t
  ; repos : Dune_pkg.Pkg_workspace.Repository.t list
  ; lock_dirs : Lock_dir.t list
  ; dir : Path.Source.t
  ; pins : Pin_stanza.Workspace.t
  ; tool_groups : Tool_group.t list
  }

val equal : t -> t -> bool
val to_dyn : t -> Dyn.t
val hash : t -> int

(** Whether package management is enabled by the workspace configuration or by
    the presence of a lock directory. *)
val pkg_enabled : t -> bool

val find_lock_dir : t -> Path.Source.t -> Lock_dir.t option

(** [lock_dir t path] is the "lock_dir" stanza for [path], or the default
    configuration when there is none. *)
val lock_dir : t -> Path.Source.t -> Lock_dir.t

val default_repositories : Dune_pkg.Pkg_workspace.Repository.t list

module Clflags : sig
  type t =
    { x : Context_name.t option
    ; profile : Profile.t option
    ; instrument_with : Lib_name.t list option
    ; workspace_file : Path.Outside_build_dir.t option
    ; config_from_command_line : Dune_config.Partial.t
    ; config_from_config_file : Dune_config.Partial.t
    }

  (** This must be called exactly once *)
  val set : t -> unit
end

(** Default name of workspace files *)
val filename : Filename.t

val workspace : unit -> t Memo.t

(** Same as [workspace ()] except that if there are errors related to fields
    other than the ones of [config], they are not reported. *)
val workspace_config : unit -> Dune_config.t Memo.t

(** Default execution parameters, updated according to what is written in the
    [dune-workspace] file. *)
val default_execution_parameters : unit -> Execution_parameters.t Memo.t

(** All the build contexts defined in the workspace. *)
val build_contexts : t -> Build_context.t list
