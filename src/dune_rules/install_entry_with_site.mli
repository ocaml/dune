(** Wrapper for install entries that uses sites *)

open Import

val make_with_site
  :  Section_with_site.t
  -> ?dst:string
  -> (loc:Loc.t -> pkg:Package.Name.t -> site:Site.t -> Section.t Memo.t)
  -> kind:Install.Entry.Unexpanded.kind
  -> Path.Build.t
  -> Install.Entry.Unexpanded.t Memo.t
