(** Scopes *)

(** A scope is a project + a library database *)

open Import

type t

val root : t -> Path.Build.t
val project : t -> Dune_project.t

(** The mounted package whose resolver the scope's project uses, if any. *)
val owner : t -> Package.Name.t option

(** Return the library database associated to this scope *)
val libs : t -> Lib.DB.t

(** Return public libraries visible from this scope. *)
val public_libs : t -> Lib.DB.t

(** Return the Rocq library database associated to this scope *)
val rocq_libs : t -> Rocq_lib.DB.t Memo.t

val resolve_executable_deps : t -> db:Lib.DB.t -> Executables.t -> Lib.Compile.t Memo.t

(** Scope databases *)
module DB : sig
  val find_by_dir : Path.Build.t -> t Memo.t
  val find_by_project_root : Context.t -> Path.Local.t option -> t Memo.t
  val find_by_project : Context_name.t -> Dune_project.t -> t Memo.t
  val for_package : t -> Package.t option -> t Memo.t
  val libs_for_package : Context_name.t -> Package.Name.t -> Lib.DB.t option Memo.t
  val public_libs : Context_name.t -> Lib.DB.t Memo.t

  module Lib_entry : sig
    type t =
      | Library of Lib.Local.t
      | Deprecated_library_name of Deprecated_library_name.t

    module Set : sig
      type entry := t

      type t =
        { libraries : Lib.Local.t list
        ; deprecated_library_names : Deprecated_library_name.t list
        }

      val partition_map : t -> f:(entry -> ('a, 'b) Either.t) -> 'a list * 'b list
    end
  end

  val lib_entries_of_package : Context_name.t -> Package.Name.t -> Lib_entry.Set.t Memo.t
  val with_all : Context.t -> f:((Dune_project.t -> t) -> 'a) -> 'a Memo.t
end
