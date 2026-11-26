open Import

(** Restrict the set of visible packages *)

module Clflags : sig
  type t =
    | No_restriction
    | Restrict of
        { names : Package.Name.Set.t
        ; command_line_option : string
          (** Which of [-p], [--only-packages], ... was passed *)
        }

  (** This must be called exactly once *)
  val set : t -> unit

  val filter_packages
    :  vendored:bool
    -> Package.t Package.Name.Map.t
    -> Package.t Package.Name.Map.t
end

type t

val enumerate : t -> [ `Set of Package.Name.Set.t | `All ]
val of_packages : Package.t Package.Name.Map.t -> t
val mem : t -> Package.Name.t -> bool
val mem_all : t -> bool

val mask
  :  (Package.t * [ `Enabled | `Disabled ]) Package.Name.Map.t
  -> vendored:Package.Name.Set.t
  -> t

val filter_packages : t -> Package.t Package.Name.Map.t -> Package.t Package.Name.Map.t
