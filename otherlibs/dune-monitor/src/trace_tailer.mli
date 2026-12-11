open Import

module Parser : sig
  type t

  val create : unit -> t
  val feed : t -> bytes -> pos:int -> len:int -> Trace_event.t list
end

val run
  :  path:Path.External.t
  -> stop:unit Lwt.t
  -> on_reset:(unit -> unit)
  -> on_events:(Trace_event.t list -> unit)
  -> unit Lwt.t
