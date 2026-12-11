(** State to track the currently running jobs *)

open Import

(** Unique job id *)
module Id : Id.S

(** Job description *)
type job =
  { pid : Pid.t option
  ; description : unit Pp.t
  ; started_at : Time.t
  ; id : Id.t
  ; prog : string
  ; args : string list
  ; dir : string option
  ; targets : string list
  ; job_slots : int
  ; categories : string list
  }

type stop =
  { id : Id.t
  ; elapsed : Time.Span.t
  ; exit_code : int option
  }

(** The possible events we can get to update the job state *)
type event =
  | Start of job
  | Stop of stop

type t

val current : t -> job Id.Map.t

val start
  :  Id.t
  -> Pid.t option
  -> description:unit Pp.t
  -> started_at:Time.t
  -> prog:string
  -> args:string list
  -> dir:string option
  -> targets:string list
  -> job_slots:int
  -> categories:string list
  -> unit Fiber.t

val stop : Id.t -> elapsed:Time.Span.t -> exit_code:int option -> unit Fiber.t
val equal : t -> t -> bool

(** If two jobs states differ by a single event, then return it. *)
val one_event_diff : last:t -> now:t -> event option

(** If all events between [last] and [now] are retained in the bounded history,
    return them in chronological order. *)
val events_since : last:t -> now:t -> event list option

(** The state variable for jobs *)
val jobs : t Fiber.Svar.t
