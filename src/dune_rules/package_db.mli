open Import

type any_package =
  | Local of Package.t
  | Installed of Dune_package.t
  | Build of unit Action_builder.t

val find_package : Context_name.t -> Package.Name.t -> any_package option Memo.t

(** Expands a package set by taking all the libraries in those packages and
    collecting the libraries in their transitive closures and then adding the
    packages that own those libraries. [with_pps] also follows preprocessors. *)
val expand_package_set
  :  with_pps:bool
  -> Context_name.t
  -> Package.Name.Set.t
  -> Package.Name.Set.t Memo.t

val section_of_any_package_site
  :  any_package
  -> Package.Name.t
  -> Loc.t
  -> Site.t
  -> Dune_section.t

val section_of_site
  :  Context_name.t
  -> loc:Loc.t
  -> pkg:Package.Name.t
  -> site:Site.t
  -> Section.t Memo.t
