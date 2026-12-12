open Stdune

(** Raised internally when an in-flight long-poll request is cancelled by the client. *)
exception Poll_cancelled

module Poller : sig
  type t

  val create : unit -> t
  val cancelled : t -> bool
  val fire_cancel : t -> unit Fiber.t
end

(** A source of state observed by long polling. [Svar] uses [Fiber.Svar.wait] to block
    until the value changes; [Computed] reads the value from a thunk and polls it every
    [poll_every] (used for state held in a plain [ref], which cannot wake waiters on its
    own). *)
module Source : sig
  type 'a t =
    | Svar of 'a Fiber.Svar.t
    | Computed of
        { get : unit -> 'a
        ; poll_every : Time.Span.t
        }

  val read : 'a t -> 'a
  val wait : 'a t -> until:('a -> bool) -> unit Fiber.t
end

(** The set of pollers belonging to a single long-poll implementation within a session,
    mapping each active poller to the last value sent to it. *)
module Active_set : sig
  type 'a t

  val create : unit -> 'a t

  (** [cancel t poller] removes [poller] from [t]. *)
  val cancel : 'a t -> Poller.t -> unit
end

(** Per-session collection of typed [Active_set.t] values, keyed by [Univ_map.Key.t]. *)
module Active_sets : sig
  type t

  val create : unit -> t
  val clear : t -> unit
  val make_key : name:string -> 'a Active_set.t Univ_map.Key.t
  val find : t -> 'a Active_set.t Univ_map.Key.t -> 'a Active_set.t option
  val find_or_create : t -> 'a Active_set.t Univ_map.Key.t -> 'a Active_set.t
end

(** [make_on_poll set source ~equal ~diff session poller] computes the response for one
    poll request against [set]: it waits (respecting [poller]'s cancellation) until
    [source]'s value differs (per [equal]) from the last one served, records it, and
    returns [diff ~last ~now]. *)
val make_on_poll
  :  'a Active_set.t
  -> 'a Source.t
  -> equal:('a -> 'a -> bool)
  -> diff:(last:'a option -> now:'a -> 'b)
  -> 'session
  -> Poller.t
  -> 'b option Fiber.t
