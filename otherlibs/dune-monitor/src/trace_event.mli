open Import

module Watcher_warning : sig
  type t =
    | Queue_overflow
    | Watcher_terminated

  val to_string : t -> string
end

module Run_id : sig
  type t

  val of_int : int -> t
  val to_int : t -> int
  val equal : t -> t -> bool
end

module Exit_status : sig
  type t =
    | Ok
    | Exit_code of int
    | Error of string

  val is_ok : t -> bool
end

module Build_outcome : sig
  type t =
    | Success
    | Failure
    | Other of string

  val to_string : t -> string
end

module Build_stats : sig
  type t =
    { outcome : Build_outcome.t option
    ; restart_duration : Time.Span.t option
    ; discovered : int option
    ; validated : int option
    ; failed : int option
    ; process_count : int option
    ; process_elapsed : Time.Span.t option
    ; memo_restore_nodes : int option
    ; memo_compute_nodes : int option
    }
end

module Kind : sig
  type t =
    | Process_finish of
        { prog : string
        ; args : string list
        ; pid : Pid.t option
        ; dir : string option
        ; status : Exit_status.t
        ; categories : string list
        ; target_files : string list
        ; user_cpu : Time.Span.t option
        ; system_cpu : Time.Span.t option
        ; maxrss : int option
        ; stdout : string option
        ; stderr : string option
        }
    | Process_start of
        { prog : string
        ; args : string list
        ; pid : Pid.t option
        ; categories : string list
        ; target_files : string list
        ; queued : Time.Span.t option
        ; job_slots : int option
        }
    | Sandbox of
        { loc : string option
        ; dir : string option
        }
    | Build_start of
        { run_id : Run_id.t option
        ; restart : bool
        ; maxrss : int option
        }
    | Build_restart of
        { run_id : Run_id.t option
        ; reasons : string list
        }
    | Build_finish of
        { run_id : Run_id.t option
        ; stats : Build_stats.t
        ; maxrss : int option
        }
    | File_watcher_warning of Watcher_warning.t
    | File_watcher_event of { path : string option }
    | Promote of
        { how : string option
        ; src : string option
        ; dst : string option
        }
    | Log of { message : string option }
    | Cache_hit of { head : string option }
    | Cache_miss of
        { target : string option
        ; reason : string option
        }
    | Gc of
        { heap : int64 option
        ; major_collections : int option
        ; minor_collections : int option
        }
    | Config_init of
        { version : string option
        ; pid : Pid.t option
        ; root : string option
        }
    | Config_exit
    | Generic of (string * string) list
end

type t =
  { cat : string
  ; name : string
  ; dur : Time.Span.t option
  ; kind : Kind.t
  ; from_action : bool
    (** Whether dune copied the event from the trace of an action, for example of
        a dune process run by a cram test. *)
  }

val of_sexp : Csexp.t -> t option
val format_span : Time.Span.t -> string
val summary : t -> string
