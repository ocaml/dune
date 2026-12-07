(** Opam install file *)

open Import

module Dst : sig
  type t

  val to_string : t -> string
  val local : t -> Path.Local.t
  val prepend_local : Path.Local.t -> t -> t
  val append_local : t -> Path.Local.t -> t

  include Dune_lang.Conv.S with type t := t

  val maybe_add_exe : t -> t
  val to_dyn : t -> Dyn.t
  val install_path : Path.t Paths.t -> Section.t -> t -> Path.t
end

type ('src, 'kind) t = private
  { src : 'src
  ; kind : 'kind
  ; dst : Dst.t
  ; section : Section.t
  ; optional : bool
  }

module Expanded : sig
  type kind =
    | File
    | Directory

  type nonrec 'src t = ('src, kind) t

  val set_src : _ t -> 'src -> 'src t

  val add_install_prefix
    :  'src t
    -> paths:Path.Local.t Paths.t
    -> prefix:Path.Local.t
    -> 'src t

  val gen_install_file : Path.t t list -> string
  val load_install_file : Path.t -> (Path.Local.t -> Path.t) -> Path.t t list
end

module Unexpanded : sig
  type kind =
    | File
    | Directory
    | Source_tree

  type nonrec t = (Path.Build.t, kind) t

  val make : Section.t -> ?dst:string -> kind:kind -> Path.Build.t -> t
  val make_with_dst : Section.t -> Dst.t -> kind:kind -> src:Path.Build.t -> t
  val expand : t -> Path.Build.t Expanded.t
  val compare : t -> t -> Ordering.t
end

module Sourced : sig
  type source =
    | User of Loc.t
    | Dune

  type nonrec 'entry t =
    { source : source
    ; entry : 'entry
    }

  module Unexpanded : sig
    type nonrec t = Unexpanded.t t

    val create : ?loc:Loc.t -> Unexpanded.t -> t
    val to_dyn : t -> Dyn.t
  end

  module Expanded : sig
    type entry := Path.Build.t Expanded.t
    type nonrec t = entry t
  end
end

val adjust_dst
  :  src:Dune_lang.String_with_vars.t
  -> dst:string option
  -> section:Section.t
  -> Dst.t

val adjust_dst' : src:Path.Build.t -> dst:string option -> section:Section.t -> Dst.t
val map_dst : ('src, 'kind) t -> f:(Dst.t -> Dst.t) -> ('src, 'kind) t
val relative_installed_path : _ t -> paths:Path.t Paths.t -> Path.t

(** [resolve_dst paths section ~site dst] is where [dst], the destination of an
    entry of [section] as written, is installed relative to the installation
    prefix. [paths] are the install paths of the entry's package relative to
    the prefix, see {!Paths.prefix_relative}. When [site] is [Some dir], [dst]
    is relative to the site directory [dir] of [section] rather than to
    [section] itself.

    [dst] is resolved against the full section or site directory before any
    normalisation, so it may leave that directory as long as it stays inside
    the prefix. It is an error for [dst] to escape the prefix or to resolve to
    the prefix root. *)
val resolve_dst
  :  Path.Local.t Paths.t
  -> Section.t
  -> site:Path.Local.t option
  -> Dst.t
  -> (Path.Local.t, [ `Escapes_prefix | `Prefix_root ]) result

(** [resolve_dst] for an entry whose destination is known not to escape the
    installation prefix. A destination at the prefix root, which is only
    accepted for source trees, resolves to [Path.Local.root]. *)
val resolved_dst_exn : _ t -> paths:Path.Local.t Paths.t -> Path.Local.t
