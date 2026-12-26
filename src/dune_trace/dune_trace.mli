open Stdune

module Category : sig
  type t =
    | Rpc
    | Gc
    | Alloc
    | Fd
    | Sandbox
    | Persistent
    | Process
    | Rules
    | Pkg
    | Scheduler
    | Promote
    | Build
    | Debug
    | Config
    | File_watcher
    | Diagnostics
    | Log
    | Cram
    | Action
    | Cache
    | Digest
    | Artifact_substitution
    | Source_copy
    | Thread
    | Runtime
    | Sat
end

module Event : sig
  module Async : sig
    type t
    type data

    val create_sandbox : loc:Loc.t -> data
    val fetch : url:string -> target:Path.t -> checksum:string option -> data
    val pkg_load_lock_dir : path:string -> data
  end

  type t

  val sandbox
    :  [ `Create | `Snapshot | `Destroy | `Extract | `Corrected ]
    -> start:Time.t
    -> stop:Time.t
    -> queued:Time.Span.t option
    -> Loc.t
    -> dir:Path.Build.t
    -> t

  val evalauted_rules : rule_total:int -> t

  module Exit_status : sig
    type error =
      | Failed of int
      | Signaled of Signal.t

    type t = (int, error) result
  end

  type targets =
    { root : Path.Build.t
    ; files : Filename.Set.t
    ; dirs : Filename.Set.t
    }

  val process_start
    :  extra_args:(string * Sexp.t) list
    -> pid:Pid.t
    -> dir:Path.t option
    -> prog:string
    -> args:string Array.Immutable.t
    -> timeout:Time.Span.t option
    -> started_at:Time.t
    -> name:string option
    -> categories:string list
    -> targets:targets option
    -> queued:Time.Span.t
    -> job_slots:int
    -> t

  val process
    :  extra_args:(string * Sexp.t) list
    -> name:string option
    -> started_at:Time.t
    -> targets:targets option
    -> categories:string list
    -> pid:Pid.t
    -> exit:Exit_status.t
    -> prog:string
    -> process_args:string Array.Immutable.t
    -> dir:Path.t option
    -> stdout:string
    -> stderr:string
    -> times:Proc.Times.t
    -> t

  val unknown_process : Proc.Process_info.t -> t

  type timeout =
    { pid : Pid.t
    ; group_leader : bool
    ; timeout : Time.Span.t
    }

  val signal_received : Signal.t -> t
  val signal_sent : Signal.t -> [ `Timeout of timeout ] -> t

  val persistent
    :  file:Path.t
    -> module_:string
    -> [ `Save | `Load ]
    -> start:Time.t
    -> stop:Time.t
    -> t

  val scan_source : name:string -> start:Time.t -> stop:Time.t -> dir:Path.Source.t -> t
  val scheduler_idle : unit -> t
  val process_cleanup_start : unit -> t
  val process_cleanup_sigkill : unit -> t
  val process_cleanup_finish : unit -> t

  val child_process_cleanup
    :  pids:Pid.t list
    -> [ `Started | `Sent_signal of Signal.t | `Finished | `Failed ]
    -> t

  val process_group_cleanup
    :  pid:Pid.t
    -> [ `Already_exited
       | `Sent_signal of Signal.t
       | `Timed_out of Time.Span.t
       | `Finished
       ]
    -> t

  val watch_build_start : run_id:int -> restart:bool -> start:Time.t -> t
  val watch_build_restart : run_id:int -> reasons:string list -> at:Time.t -> t

  type build_rules =
    { discovered : int
    ; validated : int
    ; failed : int
    }

  type memo_metrics =
    { restore_nodes : int
    ; restore_edges : int
    ; restore_blocked : int
    ; compute_nodes : int
    ; compute_edges : int
    ; compute_blocked : int
    ; cycle_detection_nodes : int
    ; cycle_detection_edges : int
    }

  val watch_build_finish
    :  run_id:int
    -> outcome:[ `Success | `Failure ]
    -> start:Time.t
    -> stop:Time.t
    -> restart_duration:Time.Span.t option
    -> rules:build_rules
    -> memo:memo_metrics
    -> t

  val init : version:string option -> t
  val gc : unit -> t
  val fd_count : unit -> t option
  val spawn_thread : name:string -> t

  val sat_solve
    :  start:Time.t
    -> dur:Time.Span.t
    -> num_variables:int
    -> num_clauses:int
    -> num_decisions:int
    -> num_conflicts:int
    -> num_opam_files:int
    -> t

  module Promote : sig
    val promote : Path.Build.t -> Path.Source.t -> t
    val register : [ `Direct | `Staged ] -> Path.Build.t -> Path.Source.t -> t
  end

  type alias =
    { dir : Path.Source.t
    ; name : string
    ; recursive : bool
    ; contexts : string list
    }

  val resolve_targets : Path.t list -> alias list -> t
  val load_dir : Path.t -> t
  val log : Log.Message.t -> t

  val error
    :  Loc.t option
    -> [< `Fatal | `User ]
    -> Exn.t
    -> Printexc.raw_backtrace option
    -> Dyn.t list
    -> t

  module Rpc : sig
    type stage =
      [ `Start
      | `Stop
      ]

    val session : id:int -> stage -> t

    val message
      :  [ `Request of Sexp.t | `Notification ]
      -> meth_:string
      -> id:int
      -> stage
      -> t

    val packet_read : id:int -> success:bool -> error:string option -> t
    val packet_write : id:int -> count:int -> t

    val accept
      :  id:int
      -> stage
      -> [ `Close | `Error of Exn_with_backtrace.t | `Accept ] option
      -> t

    val shutdown : id:int -> stage -> t
    val registry_write : path:string -> t
    val close : id:int -> t
    val dropped_write_client_disconnect : Exn.t -> t
  end

  module Cram : sig
    type times =
      { real : Time.Span.t
      ; system : Time.Span.t
      ; user : Time.Span.t
      }

    type command =
      { command : string list
      ; times : times
      }

    val test : test:Path.t -> command list -> t
  end

  module Action : sig
    val start : name:string -> start:Time.t -> t
    val finish : name:string -> start:Time.t -> t

    module Runner : sig
      type kind =
        | Spawn of Pid.t
        | Connection_start
        | Connection_established
        | Connected
        | Request_sent
        | Cancel_request_sent
        | Cancel_start
        | Disconnected

      val runner_event : name:Action_runner_name.t -> kind -> t

      val remote_rule
        :  name:Action_runner_name.t
        -> prog:string
        -> args:string list
        -> exit_code:int option
        -> cached:bool
        -> start:Time.t
        -> dur:Time.Span.t
        -> extra_args:(string * string) list
        -> t
    end

    module Rule_plugin : sig
      type kind =
        | Spawn
        | Connected
        | Request_start
        | Request_finish
        | Stop
        | Disconnected
        | Exited

      val event : name:string -> pid:Pid.t -> kind -> t
    end

    val write_file : start:Time.t -> finish:Time.t -> file:Path.t -> size:int -> t
    val trace : digest:string -> Csexp.t -> t
  end

  module Cache : sig
    val shared
      :  [ `Miss of string | `Hit ]
      -> rule_digest:string
      -> head:Path.Build.t
      -> t

    val workspace_local_miss : head:Path.Build.t -> reason:string -> t

    val fs_update
      :  cache_type:string
      -> path:Path.Outside_build_dir.t
      -> [ `Skipped | `Changed | `Unchanged ]
      -> t
  end

  module Digest : sig
    val redigest
      :  path:Path.t
      -> old_digest:string
      -> new_digest:string
      -> old_stats:Dyn.t
      -> new_stats:Dyn.t
      -> t

    val reread_dir
      :  path:Path.t
      -> old_contents:Dyn.t
      -> new_contents:Dyn.t
      -> old_stats:Dyn.t
      -> new_stats:Dyn.t
      -> t

    val dropped_stale_mtimes : Path.t list -> fs_now:Time.t -> t
  end

  val debug : (string * Dyn.t) list -> t
  val artifact_substitution : file:Path.t -> placeholder:Dyn.t -> value:string -> t

  val source_copy
    :  src:Path.Source.t
    -> dst:Path.Build.t
    -> start:Time.t
    -> stop:Time.t
    -> result:[ `Cached | `Copied ]
    -> t
end

module File_watcher_event : sig
  type kind =
    | Created
    | Deleted
    | File_changed
    | Unknown

  type sync =
    { id : int
    ; retries : int
    }

  type t =
    [ `File of Path.t * kind
    | `Queue_overflow
    | `Sync of sync
    | `Watcher_terminated
    ]

  val kind_repr : kind Repr.t
  val sync_repr : sync Repr.t
  val to_event : t -> Event.t
  val debounce_extend : files:(Path.t * kind) list -> invalidation_empty:bool -> Event.t
end

module Out : sig
  type t

  val create : [ `Path of Path.t | `Fd of Fd.t ] -> t
  val emit : ?buffered:bool -> t -> Event.t -> unit
  val start : t option -> (unit -> Event.Async.data) -> Event.Async.t option
  val finish : t -> Event.Async.t option -> unit
end

val global : unit -> Out.t option
val set_global : Out.t -> path:Path.t -> unit
val set_global_inherited_fd : ?common_args:(string * Sexp.t) list -> Fd.t -> unit
val duplicate_global_fd : unit -> Fd.t option
val always_emit : Event.t -> unit
val enabled : Category.t -> bool
val emit : ?buffered:bool -> Category.t -> (unit -> Event.t) -> unit
val emit_all : ?buffered:bool -> Category.t -> (unit -> Event.t list) -> unit
val emit_runtime : unit -> unit
val flush : unit -> unit
val reset_alloc_profile : unit -> unit
val capture_alloc_profile : [ `Build of int | `Exit ] -> Event.t option
val at_exit : At_exit.t

module Private : sig
  module Fd_count : sig
    type t =
      | Unknown
      | This of int

    val get : unit -> t
  end

  module Buffer : module type of Buffer
end
