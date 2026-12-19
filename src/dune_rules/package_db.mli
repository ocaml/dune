open Import

type any_package =
  | Local of Package.t
  | Installed of Dune_package.t
  | Build of unit Action_builder.t

val find_package : Context_name.t -> Package.Name.t -> any_package option Memo.t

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
