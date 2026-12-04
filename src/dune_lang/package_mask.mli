(** Package masks for decoding stanzas.

   Package masks describe the invariants that must be respected when
   associating a stanza with a package. *)

open Import

type t = private
  | Inside_package of Package_id.t
  (** The only valid package association is the argument *)
  | Forbidden_packages of
      { by_dir : Package_id.t Path.Local.Map.t
        (** Exclusive package directories, in context (see {!Dune_project}). *)
      ; by_id : Path.t Package_id.Map.t
        (** The same directories, as display paths for messages. *)
      }
  (** All of the packages in either map are forbidden and may not be attached
      to any stanza when this mask is set. *)

val validate : t -> loc:Loc.t -> Package_id.t -> (unit, User_message.t) result

val package_env
  :  dir:Path.Local.t
  -> packages:Package_id.t Path.Local.Map.t
  -> by_id:Path.t Package_id.Map.t
  -> t

val key : t Univ_map.Key.t
val decode : unit -> (t, _) Decoder.parser
val decode_pkg : Package_id.t option Decoder.t
