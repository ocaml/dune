(** The names in a [(modules ...)] field that do not refer to an existing
    module. Excluding such a name is an error. *)

open Import

type 'a t

val create : unit -> 'a t

(** [add t ~loc name] records that [name], written at [loc], is not an existing
    module. *)
val add : 'a t -> loc:Loc.t -> 'a -> unit

(** Raise an error for the first recorded name that [excluded] holds for. *)
val check : 'a t -> excluded:('a -> bool) -> to_string:('a -> string) -> unit
