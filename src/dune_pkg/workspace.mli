open Import

module Repository : sig
  type t

  val opam_url : t -> Loc.t * OpamUrl.t
  val set_opam_url : t -> OpamUrl.t -> t
  val hash : t -> int
  val to_dyn : t -> Dyn.t
  val equal : t -> t -> bool
  val upstream : t
  val overlay : t
  val decode : t Decoder.t

  module Name : sig
    type t

    val equal : t -> t -> bool
    val hash : t -> int
    val compare : t -> t -> ordering
    val pp : t -> 'a Pp.t

    include Stringlike with type t := t
    include Comparable_intf.S with type key := t
  end

  val name : t -> Name.t
end

val dev_tool_path_to_source_dir : Path.External.t -> Path.Source.t
