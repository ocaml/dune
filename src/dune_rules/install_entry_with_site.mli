(** Wrapper for install entries that uses sites *)

open Import

(** [make_with_site section ~package ~loc ?dst get_section ~kind src] is the
    install entry of [package] installing [src] as [dst] in [section]. The
    destination is resolved against the full section or site directory. It is
    an error, located at [loc], for it to escape the installation prefix or,
    unless [kind] is [Source_tree], to point to the prefix root. *)
val make_with_site
  :  Section_with_site.t
  -> package:Package.Name.t
  -> loc:Loc.t
  -> ?dst:string
  -> (loc:Loc.t -> pkg:Package.Name.t -> site:Site.t -> Section.t Memo.t)
  -> kind:Install.Entry.Unexpanded.kind
  -> Path.Build.t
  -> (Install.Entry.Unexpanded.t, User_message.t) result Memo.t

(** Same as Entry, but the destination can be in the site of a package *)
module Entry_with_site : sig
  type 'src t =
    { src : 'src
    ; dst : Install.Entry.Dst.t
    ; section : Section_with_site.t
    }
end
