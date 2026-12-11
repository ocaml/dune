open Import
module Diagnostic = Dune_rpc.Private.Diagnostic
module Job = Dune_rpc.Private.Job
module Progress = Dune_rpc.Private.Progress
module Server_info = Dune_rpc.Private.Server_info

module Diagnostic_id = struct
  module Key = struct
    include Diagnostic.Id

    let to_dyn t = Dyn.int (Diagnostic.Id.hash t)
  end

  type t = Diagnostic.Id.t

  let equal a b = Ordering.is_eq (Diagnostic.Id.compare a b)

  module Map = Map.Make (Key)
  module Set = Set.Make (Key) (Map)
end

module Job_id_map = Map.Make (struct
    include Job.Id

    let to_dyn t = Dyn.int (Job.Id.hash t)
  end)

module Tab = struct
  type t =
    | Diagnostics
    | Jobs
    | Trace
    | Builds

  let equal a b =
    match a, b with
    | Diagnostics, Diagnostics | Jobs, Jobs | Trace, Trace | Builds, Builds -> true
    | _, _ -> false
  ;;

  let next = function
    | Diagnostics -> Jobs
    | Jobs -> Trace
    | Trace -> Builds
    | Builds -> Diagnostics
  ;;

  let previous = function
    | Diagnostics -> Builds
    | Jobs -> Diagnostics
    | Trace -> Jobs
    | Builds -> Trace
  ;;

  let label = function
    | Diagnostics -> "Diagnostics"
    | Jobs -> "Jobs"
    | Trace -> "Trace"
    | Builds -> "Builds"
  ;;
end

module Connection = struct
  type t =
    | Waiting of { attempt : int }
    | Connected
    | Disconnected
end

module Rpc_health = struct
  type t =
    | Unknown
    | Healthy of { latency : Time.Span.t }
    | Unresponsive of { pending : Time.Span.t }

  let equal a b =
    match a, b with
    | Unknown, Unknown -> true
    | Healthy { latency = a }, Healthy { latency = b } ->
      Ordering.is_eq (Time.Span.compare a b)
    | Unresponsive { pending = a }, Unresponsive { pending = b } ->
      Ordering.is_eq (Time.Span.compare a b)
    | _, _ -> false
  ;;
end

module Trace_summary = struct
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

  let empty =
    { total_events = 0
    ; cache_stats = None
    ; last_heap = None
    ; last_maxrss = None
    ; watcher_warning = None
    ; server_info = None
    ; trace_path = None
    ; generation = 0
    }
  ;;
end

module Action = struct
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

module Toast = struct
  type kind =
    | Info
    | Error

  type t =
    { kind : kind
    ; message : string
    }
end

module Build_round = struct
  module Id = Id.Make ()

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

  let empty ~run_id ~triggers ~maxrss =
    { id = Id.gen ()
    ; run_id
    ; status = Running
    ; restarts = 0
    ; reasons = []
    ; triggers
    ; maxrss
    }
  ;;
end

module Active_process = struct
  type t =
    { categories : string list
    ; target_files : string list
    ; queued : Time.Span.t option
    ; job_slots : int option
    }
end

module Slow_action = struct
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

module Completed_job = struct
  type t =
    { job : Job.t
    ; elapsed : Time.Span.t option
    ; exit_code : int option
    }

  let compare_slowest_first a b =
    let dur_cmp =
      match a.elapsed, b.elapsed with
      | Some ea, Some eb -> Time.Span.compare eb ea
      | Some _, None -> Ordering.Lt
      | None, Some _ -> Ordering.Gt
      | None, None -> Ordering.Eq
    in
    match dur_cmp with
    | Eq -> Job.Id.compare b.job.id a.job.id
    | other -> other
  ;;
end

let max_trace_events = 500
let max_build_rounds = 100
let max_round_items = 10
let max_active_processes = 512
let max_slowest_actions = 25
let max_completed_jobs = 20

let truncate_list ~max_length xs =
  match List.truncate ~max_length xs with
  | `Truncated xs | `Not_truncated xs -> xs
;;

let add_unique_capped ~max_len xs item =
  if List.mem xs item ~equal:String.equal || List.length xs >= max_len
  then xs
  else xs @ [ item ]
;;

let add_all_unique_capped ~max_len xs items =
  List.fold_left items ~init:xs ~f:(add_unique_capped ~max_len)
;;

type completed_timing =
  { run : int option
  ; duration : Time.Span.t option
  ; action_duration : Time.Span.t
  }

type progress_state =
  { current : Progress.t
  ; last_completed : completed_timing option
  }

module Async_queue = struct
  type 'a t =
    { queue : 'a Queue.t
    ; cond : unit Lwt_condition.t
    }

  let create () = { queue = Queue.create (); cond = Lwt_condition.create () }

  let push t x =
    Queue.push t.queue x;
    Lwt_condition.signal t.cond ()
  ;;

  let clear t = Queue.clear t.queue

  let rec pop t =
    match Queue.pop t.queue with
    | Some x -> Lwt.return x
    | None -> Lwt.bind (Lwt_condition.wait t.cond) (fun () -> pop t)
  ;;
end

module Signal = struct
  type t =
    { mutable pending : bool
    ; cond : unit Lwt_condition.t
    }

  let create () = { pending = false; cond = Lwt_condition.create () }

  let trigger t =
    t.pending <- true;
    Lwt_condition.signal t.cond ()
  ;;

  let clear t = t.pending <- false

  let rec wait t =
    if t.pending
    then (
      t.pending <- false;
      Lwt.return_unit)
    else Lwt.bind (Lwt_condition.wait t.cond) (fun () -> wait t)
  ;;
end

type t =
  { connection : Connection.t Lwd.var
  ; progress : progress_state Lwd.var
  ; diagnostics : Diagnostic.t Diagnostic_id.Map.t Lwd.var
  ; jobs : Job.t Job_id_map.t Lwd.var
  ; completed_jobs : Completed_job.t list Lwd.var
  ; trace_events : Trace_event.t list Lwd.var
  ; trace_summary : Trace_summary.t Lwd.var
  ; build_rounds : Build_round.t list Lwd.var
  ; mutable pending_triggers : string list
  ; promoted_files : String.Set.t Lwd.var
  ; active_processes : Active_process.t Int.Map.t Lwd.var
  ; slowest_actions : Slow_action.t list Lwd.var
  ; mutable next_slow_action_id : int
  ; pending_promotions : Dune_rpc.Private.Pending_promotion.t list Lwd.var
  ; active_tab : Tab.t Lwd.var
  ; now : Time.t Lwd.var
  ; toast : Toast.t option Lwd.var
  ; actions : Action.t Async_queue.t
  ; rpc_health : Rpc_health.t Lwd.var
  ; server_info : Server_info.t option Lwd.var
  ; server_info_refresh : Signal.t
  ; concurrency : int option Lwd.var
  ; workspace_root : Path.External.t option Lwd.var
  ; workspaces : Workspace_registry.Instance.t list Lwd.var
  ; workspace_switches : Workspace_registry.Instance.t Async_queue.t
  ; workspaces_refresh : Signal.t
  ; open_locs : Lexbuf.Loc.t Async_queue.t
  ; copy_requests : string Async_queue.t
  }

let create () =
  { connection = Lwd.var (Connection.Waiting { attempt = 0 })
  ; progress = Lwd.var { current = Progress.Waiting; last_completed = None }
  ; diagnostics = Lwd.var Diagnostic_id.Map.empty
  ; jobs = Lwd.var Job_id_map.empty
  ; completed_jobs = Lwd.var []
  ; trace_events = Lwd.var []
  ; trace_summary = Lwd.var Trace_summary.empty
  ; build_rounds = Lwd.var []
  ; pending_triggers = []
  ; promoted_files = Lwd.var String.Set.empty
  ; active_processes = Lwd.var Int.Map.empty
  ; slowest_actions = Lwd.var []
  ; next_slow_action_id = 1
  ; pending_promotions = Lwd.var []
  ; active_tab = Lwd.var Tab.Diagnostics
  ; now = Lwd.var (Time.now ())
  ; toast = Lwd.var None
  ; actions = Async_queue.create ()
  ; rpc_health = Lwd.var Rpc_health.Unknown
  ; server_info = Lwd.var None
  ; server_info_refresh = Signal.create ()
  ; concurrency = Lwd.var None
  ; workspace_root = Lwd.var None
  ; workspaces = Lwd.var []
  ; workspace_switches = Async_queue.create ()
  ; workspaces_refresh = Signal.create ()
  ; open_locs = Async_queue.create ()
  ; copy_requests = Async_queue.create ()
  }
;;

let diagnostics t = Lwd.map (Lwd.get t.diagnostics) ~f:Diagnostic_id.Map.values
let jobs t = Lwd.map (Lwd.get t.jobs) ~f:Job_id_map.values
let completed_jobs t = Lwd.get t.completed_jobs
let trace_events t = Lwd.get t.trace_events
let trace_summary t = Lwd.get t.trace_summary
let build_rounds t = Lwd.get t.build_rounds
let promoted_files t = Lwd.get t.promoted_files
let active_processes t = Lwd.get t.active_processes
let slowest_actions t = Lwd.get t.slowest_actions
let pending_promotions t = Lwd.get t.pending_promotions
let set_pending_promotions t promotions = Lwd.set t.pending_promotions promotions
let active_tab t = Lwd.get t.active_tab
let now t = Lwd.get t.now
let toast t = Lwd.get t.toast
let set_toast t kind message = Lwd.set t.toast (Some { Toast.kind; message })
let clear_toast t = Lwd.set t.toast None

let enqueue_action t action =
  match Lwd.peek t.connection with
  | Connected -> Async_queue.push t.actions action
  | Waiting _ | Disconnected ->
    (match (action : Action.t) with
     | Refresh_pending_promotions { notify_errors = false } -> ()
     | _ -> set_toast t Error "Not connected to Dune RPC server.")
;;

let next_action t = Async_queue.pop t.actions
let rpc_health t = Lwd.get t.rpc_health

let set_rpc_health t health =
  if not (Rpc_health.equal (Lwd.peek t.rpc_health) health)
  then Lwd.set t.rpc_health health
;;

let server_info t = Lwd.get t.server_info

let set_server_info t info =
  if not (Option.equal Server_info.equal (Lwd.peek t.server_info) info)
  then Lwd.set t.server_info info
;;

let request_server_info_refresh t = Signal.trigger t.server_info_refresh
let next_server_info_refresh t = Signal.wait t.server_info_refresh
let concurrency t = Lwd.get t.concurrency
let current_concurrency t = Lwd.peek t.concurrency

let set_concurrency t concurrency =
  if not (Option.equal Int.equal (Lwd.peek t.concurrency) concurrency)
  then Lwd.set t.concurrency concurrency;
  match concurrency, Lwd.peek t.server_info with
  | Some n, Some info when not (Int.equal info.concurrency n) ->
    Lwd.set t.server_info (Some { info with concurrency = n })
  | _ -> ()
;;

let is_connected t =
  match Lwd.peek t.connection with
  | Connected -> true
  | Waiting _ | Disconnected -> false
;;

let workspace_root t = Lwd.get t.workspace_root
let current_workspace_root t = Lwd.peek t.workspace_root
let set_workspace_root t root = Lwd.set t.workspace_root root
let workspaces t = Lwd.get t.workspaces
let set_workspaces t ws = Lwd.set t.workspaces ws
let request_workspace_switch t inst = Async_queue.push t.workspace_switches inst
let next_workspace_switch t = Async_queue.pop t.workspace_switches
let request_workspaces_refresh t = Signal.trigger t.workspaces_refresh
let next_workspaces_refresh t = Signal.wait t.workspaces_refresh
let request_open_loc t loc = Async_queue.push t.open_locs loc
let next_open_loc t = Async_queue.pop t.open_locs
let request_copy t text = Async_queue.push t.copy_requests text
let next_copy t = Async_queue.pop t.copy_requests

let clear_live_session t =
  Lwd.set t.jobs Job_id_map.empty;
  set_rpc_health t Unknown;
  set_server_info t None;
  set_concurrency t None
;;

let set_connection t conn =
  (match (conn : Connection.t) with
   | Disconnected -> clear_live_session t
   | Waiting _ | Connected -> ());
  Lwd.set t.connection conn
;;

let set_progress t current =
  let prev = Lwd.peek t.progress in
  let is_new_build =
    match prev.current, (current : Progress.t) with
    | In_progress { run = Some prev_run; _ }, In_progress { run = Some next_run; _ } ->
      not (Int.equal prev_run next_run)
    | In_progress _, In_progress _ -> false
    | _, In_progress _ -> true
    | _, (Waiting | Interrupted | Success | Failed) -> false
  in
  if is_new_build && not (List.is_empty (Lwd.peek t.completed_jobs))
  then Lwd.set t.completed_jobs [];
  let last_completed =
    match prev.current, (current : Progress.t) with
    | In_progress { run; started_at; action_duration; _ }, (Success | Failed) ->
      let now = Lwd.peek t.now in
      let duration =
        Option.map started_at ~f:(fun started ->
          Time.Span.max Time.Span.zero (Time.diff now (Time.of_epoch_secs started)))
      in
      Some { run; duration; action_duration = Time.Span.of_secs action_duration }
    | _, _ -> prev.last_completed
  in
  Lwd.set t.progress { current; last_completed }
;;

let apply_diagnostics t = function
  | [] -> `Add_only []
  | events ->
    let mode, map =
      List.fold_left
        events
        ~init:(`Add_only [], Lwd.peek t.diagnostics)
        ~f:(fun (mode, acc) event ->
          match (event : Diagnostic.Event.t) with
          | Remove diag -> `Refresh, Diagnostic_id.Map.remove acc diag.id
          | Add diag ->
            let mode =
              match mode with
              | `Add_only diags -> `Add_only (diag :: diags)
              | `Refresh -> `Refresh
            in
            mode, Diagnostic_id.Map.set acc diag.id diag)
    in
    Lwd.set t.diagnostics map;
    (match mode with
     | `Add_only diags -> `Add_only (List.rev diags)
     | `Refresh -> `Refresh)
;;

let apply_jobs t = function
  | [] -> ()
  | events ->
    let map, completed, completed_changed =
      List.fold_left
        events
        ~init:(Lwd.peek t.jobs, Lwd.peek t.completed_jobs, false)
        ~f:(fun (acc, completed, changed) event ->
          match (event : Job.Event.t) with
          | Start job -> Job_id_map.set acc (Job.id job) job, completed, changed
          | Stop { id; elapsed; exit_code } ->
            let completed, changed =
              match Job_id_map.find acc id with
              | None -> completed, changed
              | Some job ->
                let elapsed =
                  Option.map elapsed ~f:(fun secs ->
                    Time.Span.of_secs (Float.max 0.0 secs))
                in
                { Completed_job.job; elapsed; exit_code } :: completed, true
            in
            Job_id_map.remove acc id, completed, changed)
    in
    Lwd.set t.jobs map;
    if completed_changed
    then (
      let sorted = List.sort completed ~compare:Completed_job.compare_slowest_first in
      Lwd.set t.completed_jobs (truncate_list ~max_length:max_completed_jobs sorted))
;;

let clear_rpc_state t =
  clear_live_session t;
  Lwd.set t.diagnostics Diagnostic_id.Map.empty;
  Lwd.set t.pending_promotions [];
  Lwd.set t.completed_jobs [];
  Lwd.set t.progress { current = Progress.Waiting; last_completed = None };
  if not (String.Set.is_empty (Lwd.peek t.promoted_files))
  then Lwd.set t.promoted_files String.Set.empty;
  Async_queue.clear t.actions;
  Signal.clear t.server_info_refresh
;;

let set_trace_path t trace_path =
  let summary = Lwd.peek t.trace_summary in
  Lwd.set t.trace_summary { summary with trace_path }
;;

let reset_trace t =
  let summary = Lwd.peek t.trace_summary in
  t.pending_triggers <- [];
  Lwd.set t.trace_events [];
  Lwd.set t.build_rounds [];
  if not (String.Set.is_empty (Lwd.peek t.promoted_files))
  then Lwd.set t.promoted_files String.Set.empty;
  Lwd.set t.active_processes Int.Map.empty;
  Lwd.set t.slowest_actions [];
  Lwd.set
    t.trace_summary
    { Trace_summary.empty with
      trace_path = summary.trace_path
    ; generation = summary.generation + 1
    }
;;

let build_start_round t rounds ~run_id ~restart ~maxrss =
  let triggers = t.pending_triggers in
  t.pending_triggers <- [];
  match rounds with
  | ({ Build_round.status = Running; _ } as head) :: rest
    when Trace_event.Run_id.equal head.run_id run_id ->
    let updated : Build_round.t =
      { head with
        restarts = (if restart then head.restarts + 1 else head.restarts)
      ; triggers = add_all_unique_capped ~max_len:max_round_items head.triggers triggers
      ; maxrss = Option.first_some maxrss head.maxrss
      }
    in
    updated :: rest
  | _ ->
    let round = Build_round.empty ~run_id ~triggers ~maxrss in
    let round = if restart then { round with restarts = 1 } else round in
    truncate_list ~max_length:max_build_rounds (round :: rounds)
;;

let build_restart_round rounds ~run_id ~reasons =
  match rounds with
  | (head : Build_round.t) :: rest
    when Option.forall run_id ~f:(Trace_event.Run_id.equal head.run_id) ->
    let updated : Build_round.t =
      { head with
        restarts = head.restarts + 1
      ; reasons = add_all_unique_capped ~max_len:max_round_items head.reasons reasons
      }
    in
    updated :: rest
  | _ -> rounds
;;

let build_finish_round t rounds ~run_id ~dur ~stats ~maxrss =
  let apply_finish (base : Build_round.t) : Build_round.t =
    { base with
      status = Finished { dur; stats }
    ; maxrss = Option.first_some maxrss base.maxrss
    }
  in
  match rounds, run_id with
  | (head : Build_round.t) :: rest, Some id when Trace_event.Run_id.equal head.run_id id
    -> apply_finish head :: rest
  | (head : Build_round.t) :: rest, None -> apply_finish head :: rest
  | _, Some id ->
    let triggers = t.pending_triggers in
    t.pending_triggers <- [];
    let base = Build_round.empty ~run_id:id ~triggers ~maxrss in
    truncate_list ~max_length:max_build_rounds (apply_finish base :: rounds)
  | [], None -> rounds
;;

let insert_slow_action slowest (item : Slow_action.t) =
  let rec insert remaining acc = function
    | _ when remaining <= 0 -> slowest
    | [] -> List.rev (item :: acc)
    | (x : Slow_action.t) :: xs ->
      (match Time.Span.compare item.dur x.dur with
       | Gt ->
         let tail = truncate_list ~max_length:(remaining - 1) (x :: xs) in
         List.rev_append acc (item :: tail)
       | Lt | Eq -> insert (remaining - 1) (x :: acc) xs)
  in
  insert max_slowest_actions [] slowest
;;

let record_process_finish
      t
      slowest
      ~dur
      ~prog
      ~args
      ~dir
      ~status
      ~categories
      ~target_files
      ~user_cpu
      ~system_cpu
      ~maxrss
      ~stdout
      ~stderr
  =
  match dur with
  | Some dur when Time.Span.to_ns dur > 0 ->
    let id = t.next_slow_action_id in
    t.next_slow_action_id <- id + 1;
    let cpu = Option.merge user_cpu system_cpu ~f:Time.Span.add in
    let label =
      match target_files with
      | first :: _ -> Printf.sprintf "%s -> %s" (Filename.basename prog) first
      | [] -> Filename.basename prog
    in
    let item : Slow_action.t =
      { id
      ; kind =
          Process
            { command = String.concat ~sep:" " (prog :: args)
            ; target_files
            ; categories
            ; status
            ; cpu
            ; maxrss
            ; stdout
            ; stderr
            }
      ; label
      ; dir
      ; dur
      }
    in
    insert_slow_action slowest item
  | _ -> slowest
;;

let record_sandbox t slowest ~name ~dur ~loc ~dir =
  match dur with
  | Some dur when Time.Span.to_ns dur > 0 ->
    let id = t.next_slow_action_id in
    t.next_slow_action_id <- id + 1;
    let label =
      match loc with
      | Some loc -> Printf.sprintf "sandbox/%s (%s)" name loc
      | None -> Printf.sprintf "sandbox/%s" name
    in
    insert_slow_action slowest { id; kind = Sandbox; label; dir; dur }
  | _ -> slowest
;;

type trace_acc =
  { events : Trace_event.t list
  ; summary : Trace_summary.t
  ; rounds : Build_round.t list
  ; promoted : String.Set.t
  ; active : Active_process.t Int.Map.t
  ; slowest : Slow_action.t list
  }

let apply_trace_event t acc (event : Trace_event.t) =
  let summary = { acc.summary with total_events = acc.summary.total_events + 1 } in
  let acc = { acc with events = event :: acc.events; summary } in
  match event.kind with
  | Cache_hit _ ->
    let prev = Option.value summary.cache_stats ~default:{ hits = 0; misses = 0 } in
    { acc with
      summary = { summary with cache_stats = Some { prev with hits = prev.hits + 1 } }
    }
  | Cache_miss _ ->
    let prev = Option.value summary.cache_stats ~default:{ hits = 0; misses = 0 } in
    { acc with
      summary = { summary with cache_stats = Some { prev with misses = prev.misses + 1 } }
    }
  | Gc { heap = Some _ as last_heap; _ } ->
    { acc with summary = { summary with last_heap } }
  | File_watcher_warning w ->
    { acc with summary = { summary with watcher_warning = Some w } }
  | File_watcher_event { path = Some path } ->
    t.pending_triggers
    <- add_unique_capped ~max_len:max_round_items t.pending_triggers path;
    acc
  | Config_init { version; pid; root } ->
    { acc with summary = { summary with server_info = Some { version; pid; root } } }
  | Build_start { run_id; restart; maxrss } ->
    let summary =
      { summary with last_maxrss = Option.first_some maxrss summary.last_maxrss }
    in
    let rounds =
      match run_id with
      | None -> acc.rounds
      | Some run_id -> build_start_round t acc.rounds ~run_id ~restart ~maxrss
    in
    let promoted =
      if String.Set.is_empty acc.promoted then acc.promoted else String.Set.empty
    in
    { acc with summary; rounds; promoted }
  | Build_restart { run_id; reasons } ->
    { acc with rounds = build_restart_round acc.rounds ~run_id ~reasons }
  | Build_finish { run_id; stats; maxrss } ->
    let summary =
      { summary with last_maxrss = Option.first_some maxrss summary.last_maxrss }
    in
    let rounds = build_finish_round t acc.rounds ~run_id ~dur:event.dur ~stats ~maxrss in
    let active = if Int.Map.is_empty acc.active then acc.active else Int.Map.empty in
    { acc with summary; rounds; active }
  | Promote { how = Some "staged"; _ } | Promote { dst = None; _ } -> acc
  | Promote { dst = Some dst; _ } ->
    if String.Set.mem acc.promoted dst
    then acc
    else { acc with promoted = String.Set.add acc.promoted dst }
  | Process_start { pid = Some pid; categories; target_files; queued; job_slots; _ } ->
    let active =
      if Int.Map.cardinal acc.active >= max_active_processes
      then Int.Map.empty
      else acc.active
    in
    let info : Active_process.t = { categories; target_files; queued; job_slots } in
    { acc with active = Int.Map.set active (Pid.to_int pid) info }
  | Process_finish
      { prog
      ; args
      ; pid
      ; dir
      ; status
      ; categories
      ; target_files
      ; user_cpu
      ; system_cpu
      ; maxrss
      ; stdout
      ; stderr
      } ->
    let active =
      match pid with
      | Some pid when Int.Map.mem acc.active (Pid.to_int pid) ->
        Int.Map.remove acc.active (Pid.to_int pid)
      | _ -> acc.active
    in
    let slowest =
      record_process_finish
        t
        acc.slowest
        ~dur:event.dur
        ~prog
        ~args
        ~dir
        ~status
        ~categories
        ~target_files
        ~user_cpu
        ~system_cpu
        ~maxrss
        ~stdout
        ~stderr
    in
    { acc with active; slowest }
  | Sandbox { loc; dir } ->
    let slowest =
      record_sandbox t acc.slowest ~name:event.name ~dur:event.dur ~loc ~dir
    in
    { acc with slowest }
  | Gc { heap = None; _ }
  | File_watcher_event { path = None }
  | Process_start { pid = None; _ }
  | Log _ | Config_exit | Generic _ -> acc
;;

let add_trace_events t = function
  | [] -> ()
  | new_events ->
    let rounds0 = Lwd.peek t.build_rounds in
    let promoted0 = Lwd.peek t.promoted_files in
    let active0 = Lwd.peek t.active_processes in
    let slowest0 = Lwd.peek t.slowest_actions in
    let init =
      { events = Lwd.peek t.trace_events
      ; summary = Lwd.peek t.trace_summary
      ; rounds = rounds0
      ; promoted = promoted0
      ; active = active0
      ; slowest = slowest0
      }
    in
    let { events; summary; rounds; promoted; active; slowest } =
      List.fold_left new_events ~init ~f:(apply_trace_event t)
    in
    Lwd.set t.trace_events (truncate_list ~max_length:max_trace_events events);
    Lwd.set t.trace_summary summary;
    if Stdlib.( != ) rounds rounds0 then Lwd.set t.build_rounds rounds;
    if Stdlib.( != ) promoted promoted0 then Lwd.set t.promoted_files promoted;
    if Stdlib.( != ) active active0 then Lwd.set t.active_processes active;
    if Stdlib.( != ) slowest slowest0 then Lwd.set t.slowest_actions slowest
;;

let set_active_tab t tab = Lwd.set t.active_tab tab
let next_tab t = Lwd.set t.active_tab (Tab.next (Lwd.peek t.active_tab))
let previous_tab t = Lwd.set t.active_tab (Tab.previous (Lwd.peek t.active_tab))
let set_now t now = Lwd.set t.now now
let current_diagnostics t = Diagnostic_id.Map.values (Lwd.peek t.diagnostics)
let current_job_count t = Job_id_map.cardinal (Lwd.peek t.jobs)
let current_completed_jobs t = Lwd.peek t.completed_jobs

let is_in_progress t =
  match (Lwd.peek t.progress).current with
  | Progress.In_progress _ -> true
  | Waiting | Interrupted | Success | Failed -> false
;;

let format_timing_sections ~run ~duration ~action_duration =
  let duration_secs =
    Option.map duration ~f:(fun d -> Float.max 0.0 (Time.Span.to_secs d))
  in
  let action_secs = Time.Span.to_secs action_duration in
  let duration_s = Option.map duration_secs ~f:(Printf.sprintf "[%.1fs]") in
  let parallelism_s =
    match duration_secs with
    | Some d when d > 0.0 && action_secs > 0.0 ->
      Some (Printf.sprintf "[%.1fx]" (action_secs /. d))
    | _ -> None
  in
  let run_s = Option.map run ~f:(Printf.sprintf "[#%d]") in
  List.filter_opt [ duration_s; parallelism_s; run_s ]
;;

let waiting_for_file_system_changes ~completed_suffix message =
  match completed_suffix with
  | "" -> Pp.seq message (Pp.verbatim ", waiting for filesystem changes...")
  | suffix ->
    Pp.seq message (Pp.verbatim (", waiting for filesystem changes... " ^ suffix))
;;

let error_diagnostic_count diagnostics =
  Diagnostic_id.Map.fold diagnostics ~init:0 ~f:(fun { Diagnostic.severity; _ } count ->
    match severity with
    | Some Error | None -> count + 1
    | Some Warning -> count)
;;

let had_errors count =
  match count with
  | 0 -> Pp.verbatim "Build failed"
  | 1 -> Pp.verbatim "Had 1 error"
  | n -> Pp.textf "Had %d errors" n
;;

let completed_suffix = function
  | None -> ""
  | Some { run; duration; action_duration } ->
    format_timing_sections ~run ~duration ~action_duration |> String.concat ~sep:" "
;;

let rpc_health_suffix (health : Rpc_health.t) =
  match health with
  | Unknown -> Pp.nop
  | Healthy { latency } ->
    let latency_ms =
      max 0 (int_of_float ((Time.Span.to_secs latency *. 1000.0) +. 0.5))
    in
    let text = Printf.sprintf " [rpc: %dms]" latency_ms in
    if latency_ms >= 500
    then Pp.tag User_message.Style.Warning (Pp.verbatim text)
    else Pp.verbatim text
  | Unresponsive { pending } ->
    let pending_secs = max 1 (int_of_float (Time.Span.to_secs pending +. 0.5)) in
    Pp.tag
      User_message.Style.Error
      (Pp.verbatim (Printf.sprintf " [rpc: unresponsive (%ds)]" pending_secs))
;;

let concurrency_suffix = function
  | None -> Pp.nop
  | Some concurrency -> Pp.verbatim (Printf.sprintf " [-j %d]" concurrency)
;;

let format_status_from
      ~animate_waiting
      ~connection
      ~progress
      ~diagnostic_count
      ~job_count
      ~workspace_count
      ~last_completed
      ~rpc_health
      ~concurrency
      ~now
  =
  match (connection : Connection.t) with
  | Waiting { attempt } ->
    let dots = if animate_waiting then String.make (attempt mod 4) '.' else "..." in
    let hint =
      if workspace_count > 0
      then
        Printf.sprintf
          " (%d workspace%s available; press 'W' to switch)"
          workspace_count
          (if workspace_count = 1 then "" else "s")
      else ""
    in
    Pp.verbatim ("Waiting for RPC server" ^ dots ^ hint)
  | Disconnected ->
    Pp.tag User_message.Style.Error (Pp.verbatim "Lost connection to server.")
  | Connected ->
    let base =
      match (progress : Progress.t) with
      | Waiting -> Pp.verbatim "Initializing..."
      | In_progress
          { complete
          ; remaining
          ; failed
          ; running_jobs
          ; goals
          ; run
          ; started_at
          ; action_duration
          } ->
        let total = complete + remaining in
        let percent = if total = 0 then 0 else 100 * complete / total in
        let failed_str =
          if failed = 0 then "" else Printf.sprintf " (failed: %d)" failed
        in
        let goals_s = Option.some_if (goals > 1) (Printf.sprintf "[%d goals]" goals) in
        let duration =
          Option.map started_at ~f:(fun started ->
            Time.Span.max Time.Span.zero (Time.diff now (Time.of_epoch_secs started)))
        in
        let extras =
          Option.to_list goals_s
          @ format_timing_sections
              ~run
              ~duration
              ~action_duration:(Time.Span.of_secs action_duration)
        in
        let suffix =
          match extras with
          | [] -> ""
          | parts -> " " ^ String.concat ~sep:" " parts
        in
        Pp.verbatim
          (Printf.sprintf
             "Done: %d%% (%d/%d, %d left)%s (jobs: %d)%s"
             percent
             complete
             total
             remaining
             failed_str
             (max running_jobs job_count)
             suffix)
      | Interrupted -> Pp.verbatim "Restarting current build..."
      | Success ->
        let completed_suffix = completed_suffix last_completed in
        Pp.tag User_message.Style.Success (Pp.verbatim "Success")
        |> waiting_for_file_system_changes ~completed_suffix
      | Failed ->
        let completed_suffix = completed_suffix last_completed in
        Pp.tag User_message.Style.Error (had_errors diagnostic_count)
        |> waiting_for_file_system_changes ~completed_suffix
    in
    Pp.seq base (Pp.seq (concurrency_suffix concurrency) (rpc_health_suffix rpc_health))
;;

let status_pp t =
  let open Lwd_syntax in
  let+ connection = Lwd.get t.connection
  and+ progress = Lwd.get t.progress
  and+ diagnostics = Lwd.get t.diagnostics
  and+ jobs = Lwd.get t.jobs
  and+ workspaces = Lwd.get t.workspaces
  and+ rpc_health = Lwd.get t.rpc_health
  and+ concurrency = Lwd.get t.concurrency
  and+ now = Lwd.get t.now in
  format_status_from
    ~animate_waiting:true
    ~connection
    ~progress:progress.current
    ~diagnostic_count:(error_diagnostic_count diagnostics)
    ~job_count:(Job_id_map.cardinal jobs)
    ~workspace_count:(List.length workspaces)
    ~last_completed:progress.last_completed
    ~rpc_health
    ~concurrency
    ~now
;;

let progress_fraction t =
  let open Lwd_syntax in
  let+ connection = Lwd.get t.connection
  and+ progress = Lwd.get t.progress in
  match connection, progress.current with
  | Connected, Progress.In_progress { complete; remaining; _ } ->
    let total = complete + remaining in
    Option.some_if (total > 0) (float_of_int complete /. float_of_int total)
  | _, _ -> None
;;

let format_status_plain t =
  format_status_from
    ~animate_waiting:false
    ~connection:(Lwd.peek t.connection)
    ~progress:(Lwd.peek t.progress).current
    ~diagnostic_count:(error_diagnostic_count (Lwd.peek t.diagnostics))
    ~job_count:(Job_id_map.cardinal (Lwd.peek t.jobs))
    ~workspace_count:0
    ~last_completed:None
    ~rpc_health:Rpc_health.Unknown
    ~concurrency:None
    ~now:(Lwd.peek t.now)
;;
