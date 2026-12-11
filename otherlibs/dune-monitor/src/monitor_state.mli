open Import

module Diagnostic_id : sig
  type t = Dune_rpc.Private.Diagnostic.Id.t

  val equal : t -> t -> bool

  module Map : Map.S with type key = t
  module Set : Set.S with type elt = t and type 'a map = 'a Map.t
end

module Tab : sig
  type t =
    | Diagnostics
    | Jobs
    | Trace
    | Builds

  val equal : t -> t -> bool
  val label : t -> string
end

module Connection : sig
  type t =
    | Waiting of { attempt : int }
    | Connected
    | Disconnected
end

module Rpc_health : sig
  type t =
    | Unknown
    | Healthy of { latency : Time.Span.t }
    | Unresponsive of { pending : Time.Span.t }
end

module Trace_summary : sig
  type cache_stats =
    { hits : int
    ; misses : int
    }

  type server_info =
    { version : string option
    ; pid : Pid.t option
    ; root : string option
    }

  type t =
    { total_events : int
    ; cache_stats : cache_stats option
    ; last_heap : int64 option
    ; last_maxrss : int option
    ; watcher_warning : Trace_event.Watcher_warning.t option
    ; server_info : server_info option
    ; trace_path : Path.External.t option
    ; generation : int
    }
end

module Action : sig
  type t =
    | Build_targets of string list
    | Promote_files of string list
    | Promote_all
    | Refresh_pending_promotions of { notify_errors : bool }
    | Format
    | Runtest
    | Flush_file_watcher
    | Shutdown
    | Set_concurrency of int
end

module Toast : sig
  type kind =
    | Info
    | Error

  type t =
    { kind : kind
    ; message : string
    }
end

module Build_round : sig
  (** A history entry keeps its identity even when a trace run ID is reused. *)
  module Id : sig
    type t

    val equal : t -> t -> bool
  end

  type finished =
    { dur : Time.Span.t option
    ; stats : Trace_event.Build_stats.t
    }

  type status =
    | Running
    | Finished of finished

  type t =
    { id : Id.t
    ; run_id : Trace_event.Run_id.t
    ; status : status
    ; restarts : int
    ; reasons : string list
    ; triggers : string list
    ; maxrss : int option
    }
end

module Active_process : sig
  type t =
    { categories : string list
    ; target_files : string list
    ; queued : Time.Span.t option
    ; job_slots : int option
    }
end

module Slow_action : sig
  type kind =
    | Process of
        { command : string
        ; target_files : string list
        ; categories : string list
        ; status : Trace_event.Exit_status.t
        ; cpu : Time.Span.t option
        ; maxrss : int option
        ; stdout : string option
        ; stderr : string option
        }
    | Sandbox

  type t =
    { id : int
    ; kind : kind
    ; label : string
    ; dir : string option
    ; dur : Time.Span.t
    }
end

module Peeked_job : sig
  type t =
    { id : Dune_rpc.Private.Job.Id.t
    ; output : Dune_rpc.Private.Job_output.t option
    }
end

type t

val create : unit -> t
val diagnostics : t -> Dune_rpc.Private.Diagnostic.t list Lwd.t
val jobs : t -> Dune_rpc.Private.Job.t list Lwd.t
val peeked_job : t -> Peeked_job.t option Lwd.t
val current_peeked_job_id : t -> Dune_rpc.Private.Job.Id.t option
val set_peeked_job : t -> Dune_rpc.Private.Job.Id.t option -> unit

val set_peeked_job_output
  :  t
  -> Dune_rpc.Private.Job.Id.t
  -> Dune_rpc.Private.Job_output.t
  -> unit

val clear_peeked_job_if : t -> Dune_rpc.Private.Job.Id.t -> unit
val next_peek_job : t -> unit Lwt.t
val trace_events : t -> Trace_event.t list Lwd.t
val trace_summary : t -> Trace_summary.t Lwd.t
val build_rounds : t -> Build_round.t list Lwd.t
val promoted_files : t -> String.Set.t Lwd.t
val active_processes : t -> Active_process.t Int.Map.t Lwd.t
val slowest_actions : t -> Slow_action.t list Lwd.t
val pending_promotions : t -> Dune_rpc.Private.Pending_promotion.t list Lwd.t
val set_pending_promotions : t -> Dune_rpc.Private.Pending_promotion.t list -> unit
val active_tab : t -> Tab.t Lwd.t
val now : t -> Time.t Lwd.t
val toast : t -> Toast.t option Lwd.t
val set_toast : t -> Toast.kind -> string -> unit
val clear_toast : t -> unit
val enqueue_action : t -> Action.t -> unit
val next_action : t -> Action.t Lwt.t
val rpc_health : t -> Rpc_health.t Lwd.t
val server_info : t -> Dune_rpc.Private.Server_info.t option Lwd.t
val set_server_info : t -> Dune_rpc.Private.Server_info.t option -> unit
val request_server_info_refresh : t -> unit
val next_server_info_refresh : t -> unit Lwt.t
val concurrency : t -> int option Lwd.t
val current_concurrency : t -> int option
val set_concurrency : t -> int option -> unit
val is_connected : t -> bool
val workspace_root : t -> Path.External.t option Lwd.t
val current_workspace_root : t -> Path.External.t option
val set_workspace_root : t -> Path.External.t option -> unit
val workspaces : t -> Workspace_registry.Instance.t list Lwd.t
val set_workspaces : t -> Workspace_registry.Instance.t list -> unit
val request_workspace_switch : t -> Workspace_registry.Instance.t -> unit
val next_workspace_switch : t -> Workspace_registry.Instance.t Lwt.t
val request_workspaces_refresh : t -> unit
val next_workspaces_refresh : t -> unit Lwt.t
val request_open_loc : t -> Lexbuf.Loc.t -> unit
val next_open_loc : t -> Lexbuf.Loc.t Lwt.t
val request_copy : t -> string -> unit
val next_copy : t -> string Lwt.t
val set_connection : t -> Connection.t -> unit
val set_rpc_health : t -> Rpc_health.t -> unit
val set_progress : t -> Dune_rpc.Private.Progress.t -> unit

val apply_diagnostics
  :  t
  -> Dune_rpc.Private.Diagnostic.Event.t list
  -> [ `Add_only of Dune_rpc.Private.Diagnostic.t list | `Refresh ]

val apply_jobs : t -> Dune_rpc.Private.Job.Event.t list -> unit
val clear_rpc_state : t -> unit
val set_trace_path : t -> Path.External.t option -> unit
val reset_trace : t -> unit
val add_trace_events : t -> Trace_event.t list -> unit
val set_active_tab : t -> Tab.t -> unit
val next_tab : t -> unit
val previous_tab : t -> unit
val set_now : t -> Time.t -> unit
val current_diagnostics : t -> Dune_rpc.Private.Diagnostic.t list
val current_job_count : t -> int
val is_in_progress : t -> bool
val status_pp : t -> User_message.Style.t Pp.t Lwd.t
val progress_fraction : t -> float option Lwd.t
val format_status_plain : t -> User_message.Style.t Pp.t
