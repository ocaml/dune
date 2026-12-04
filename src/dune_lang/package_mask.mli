(** Package masks for decoding stanzas.

   Package masks describe the invariants that must be respected when
   associating a stanza with a package. *)

open Import

type t = private
  | Inside_package of Package_id.t
  (** The only valid package association is the argument *)
  | Forbidden_packages of Package_id.t Path.Local.Map.t
  (** Exclusive package directories, in context (see {!Dune_project}). The
      packages in this map are forbidden and may not be attached to any stanza
      when this mask is set. *)

val package_env : dir:Path.Local.t -> packages:Package_id.t Path.Local.Map.t -> t
val key : t Univ_map.Key.t
val decode : unit -> (t, _) Decoder.parser
val decode_pkg : Package_id.t option Decoder.t
