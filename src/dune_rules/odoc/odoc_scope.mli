(** Naming of libraries and packages in the generated documentation *)

open Import

module Scope_key : sig
  (** [find_private_lib context s] is the private library without a package
      whose unique name is [s], or [None] if [s] is not such a name. *)
  val find_private_lib : Context_name.t -> string -> Lib.t option Memo.t

  (** [of_string context s] finds the library named by [s], which is either a
      public library name or a private library unique name. *)
  val of_string : Context_name.t -> string -> (Lib_name.t * Lib.DB.t) Memo.t
end

(** Unique name of a local library: its name if it is public, or
    [name@key] where [key] identifies its project if it is private. *)
val lib_unique_name : Lib.t -> string

(** {1 Parent ID}

    See odoc's [driver.mld]. *)

(** Parent id of the pages of a package: [pkg]. *)
val pkg_parent_id : Package.Name.t -> string

(** Parent id of the pages of a package in the directory [dir] of its
    documentation: [pkg/dir]. *)
val pkg_page_parent_id : Package.Name.t -> dir:Path.Local.t -> string

(** Parent id of the modules of a library:
    - [pkg/pkg.foo] for a public library [pkg.foo];
    - [pkg/pkg.__private__.foo] for a private library [foo] of package
      [pkg], which is the name it is installed under;
    - [foo@key] for a private library [foo] without a package, where [key]
      identifies its project. *)
val lib_parent_id : Lib.Local.t -> string
