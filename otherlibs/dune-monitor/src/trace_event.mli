open Import

module Watcher_warning : sig
  type t =
    | Queue_overflow
    | Watcher_terminated

  val to_string : t -> string
end

module File_watcher : sig
  type t =
    | Warning of Watcher_warning.t
    | Event of
        { kind : string
        ; path : string option
        }
end

module Run_id : sig
  type t

  val of_int : int -> t
  val to_int : t -> int
  val equal : t -> t -> bool
  val compare : t -> t -> Ordering.t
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
    | Interrupted
    | Other of string

  val of_string : string -> t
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

module Byte_size : sig
  type t

  val of_bytes : int64 -> t option
  val of_words : int -> t option
  val to_bytes : t -> int64
  val to_string : t -> string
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
        ; dir : string option
        ; categories : string list
        ; target_files : string list
        ; queued : Time.Span.t option
        ; job_slots : int option
        }
    | Sandbox of
        { op : string
        ; loc : string option
        ; dir : string option
        ; queued : Time.Span.t option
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
    | File_watcher of File_watcher.t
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
        ; scope : [ `Shared | `Workspace_local ]
        }
    | Gc of
        { heap : Byte_size.t option
        ; major_collections : int option
        ; minor_collections : int option
        }
    | Cram of
        { test : string option
        ; command_count : int
        ; slowest_command : (string * Time.Span.t) option
        }
    | Pkg_fetch of
        { url : string option
        ; target : string option
        }
    | Config_init of
        { version : string option
        ; pid : Pid.t option
        ; root : string option
        ; argv : string list
        }
    | Config_exit
    | Generic of (string * string) list
end

type t =
  { cat : string
  ; name : string
  ; ts : Time.t
  ; dur : Time.Span.t option
  ; kind : Kind.t
  }

val of_sexp : Csexp.t -> t option
val format_span : Time.Span.t -> string
val summary : t -> string
