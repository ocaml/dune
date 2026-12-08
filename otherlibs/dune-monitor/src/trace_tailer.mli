module Parser : sig
  type t

  val create : unit -> t
  val feed : t -> bytes -> pos:int -> len:int -> Trace_event.t list
end

val run
  :  path:string
  -> stop:unit Lwt.t
  -> on_reset:(unit -> unit)
  -> on_events:(Trace_event.t list -> unit)
  -> unit Lwt.t
