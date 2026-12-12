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
    ; argv : string list
    }

  type t =
    { total_events : int
    ; cache_stats : cache_stats option
    ; last_heap : Trace_event.Byte_size.t option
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
    { pid : Pid.t
    ; dir : string option
    ; categories : string list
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

let max_trace_events = 500
let max_build_rounds = 100
let max_round_items = 10
let max_active_processes = 512
let max_slowest_actions = 25

let add_unique_capped ~max_len xs item =
  if List.exists xs ~f:(String.equal item) || List.length xs >= max_len
  then xs
  else xs @ [ item ]
;;

let add_all_unique_capped ~max_len xs items =
  List.fold_left items ~init:xs ~f:(add_unique_capped ~max_len)
;;

type build_timing =
  { run : Trace_event.Run_id.t option
  ; started_at : Time.t option
  ; action_duration : Time.Span.t
  }

type completed_timing =
  { run : Trace_event.Run_id.t option
  ; duration : Time.Span.t option
  ; action_duration : Time.Span.t
  }

type t =
  { connection : Connection.t Lwd.var
  ; progress : Progress.t Lwd.var
  ; mutable last_in_progress : build_timing option
  ; last_completed : completed_timing option Lwd.var
  ; mutable diagnostics_map : Diagnostic.t Diagnostic_id.Map.t
  ; diagnostics : Diagnostic.t list Lwd.var
  ; mutable jobs_map : Job.t Job_id_map.t
  ; jobs : Job.t list Lwd.var
  ; trace_events : Trace_event.t list Lwd.var
  ; trace_summary : Trace_summary.t Lwd.var
  ; build_rounds : Build_round.t list Lwd.var
  ; mutable pending_triggers : string list
  ; promoted_files : String.Set.t Lwd.var
  ; active_processes : Active_process.t Int.Map.t Lwd.var
  ; slowest_actions : Slow_action.t list Lwd.var
  ; mutable next_slow_action_id : int
  ; active_tab : Tab.t Lwd.var
  ; now : Time.t Lwd.var
  ; toast : Toast.t option Lwd.var
  ; action_queue : Action.t Queue.t
  ; mutable action_waiter : Action.t option Lwt.u option
  ; rpc_health : Rpc_health.t Lwd.var
  ; server_info : Server_info.t option Lwd.var
  ; mutable server_info_refresh_pending : bool
  ; mutable server_info_refresh_waiter : unit option Lwt.u option
  ; concurrency : int option Lwd.var
  ; workspace_root : Path.External.t option Lwd.var
  ; workspaces : Workspace_registry.Instance.t list Lwd.var
  ; workspace_switch_stream : Workspace_registry.Instance.t Lwt_stream.t
  ; push_workspace_switch : Workspace_registry.Instance.t option -> unit
  ; workspaces_refresh_stream : unit Lwt_stream.t
  ; push_workspaces_refresh : unit option -> unit
  ; open_loc_stream : Lexbuf.Loc.t Lwt_stream.t
  ; push_open_loc : Lexbuf.Loc.t option -> unit
  }

let create () =
  let workspace_switch_stream, push_workspace_switch = Lwt_stream.create () in
  let workspaces_refresh_stream, push_workspaces_refresh = Lwt_stream.create () in
  let open_loc_stream, push_open_loc = Lwt_stream.create () in
  { connection = Lwd.var (Connection.Waiting { attempt = 0 })
  ; progress = Lwd.var Progress.Waiting
  ; last_in_progress = None
  ; last_completed = Lwd.var None
  ; diagnostics_map = Diagnostic_id.Map.empty
  ; diagnostics = Lwd.var []
  ; jobs_map = Job_id_map.empty
  ; jobs = Lwd.var []
  ; trace_events = Lwd.var []
  ; trace_summary = Lwd.var Trace_summary.empty
  ; build_rounds = Lwd.var []
  ; pending_triggers = []
  ; promoted_files = Lwd.var String.Set.empty
  ; active_processes = Lwd.var Int.Map.empty
  ; slowest_actions = Lwd.var []
  ; next_slow_action_id = 1
  ; active_tab = Lwd.var Tab.Diagnostics
  ; now = Lwd.var (Time.now ())
  ; toast = Lwd.var None
  ; action_queue = Queue.create ()
  ; action_waiter = None
  ; rpc_health = Lwd.var Rpc_health.Unknown
  ; server_info = Lwd.var None
  ; server_info_refresh_pending = false
  ; server_info_refresh_waiter = None
  ; concurrency = Lwd.var None
  ; workspace_root = Lwd.var None
  ; workspaces = Lwd.var []
  ; workspace_switch_stream
  ; push_workspace_switch
  ; workspaces_refresh_stream
  ; push_workspaces_refresh
  ; open_loc_stream
  ; push_open_loc
  }
;;

let diagnostics t = Lwd.get t.diagnostics
let jobs t = Lwd.get t.jobs
let trace_events t = Lwd.get t.trace_events
let trace_summary t = Lwd.get t.trace_summary
let build_rounds t = Lwd.get t.build_rounds
let promoted_files t = Lwd.get t.promoted_files
let active_processes t = Lwd.get t.active_processes
let slowest_actions t = Lwd.get t.slowest_actions
let active_tab t = Lwd.get t.active_tab
let now t = Lwd.get t.now
let toast t = Lwd.get t.toast
let set_toast t toast = Lwd.set t.toast toast

let enqueue_action t action =
  match Lwd.peek t.connection with
  | Connected ->
    (match t.action_waiter with
     | Some waiter ->
       t.action_waiter <- None;
       Lwt.wakeup_later waiter (Some action)
     | None -> Queue.push t.action_queue action)
  | Waiting _ | Disconnected ->
    set_toast
      t
      (Some { Toast.kind = Error; message = "Not connected to Dune RPC server." })
;;

let next_action t =
  match Queue.pop t.action_queue with
  | Some action -> Lwt.return_some action
  | None ->
    let p, u = Lwt.task () in
    t.action_waiter <- Some u;
    Lwt.on_cancel p (fun () ->
      match t.action_waiter with
      | Some cur when cur == u -> t.action_waiter <- None
      | Some _ | None -> ());
    p
;;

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

let request_server_info_refresh t =
  match t.server_info_refresh_waiter with
  | Some waiter ->
    t.server_info_refresh_waiter <- None;
    Lwt.wakeup_later waiter (Some ())
  | None -> t.server_info_refresh_pending <- true
;;

let next_server_info_refresh t =
  if t.server_info_refresh_pending
  then (
    t.server_info_refresh_pending <- false;
    Lwt.return_some ())
  else (
    let p, u = Lwt.task () in
    t.server_info_refresh_waiter <- Some u;
    Lwt.on_cancel p (fun () ->
      match t.server_info_refresh_waiter with
      | Some cur when cur == u -> t.server_info_refresh_waiter <- None
      | Some _ | None -> ());
    p)
;;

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
let request_workspace_switch t inst = t.push_workspace_switch (Some inst)
let next_workspace_switch t = Lwt_stream.get t.workspace_switch_stream
let request_workspaces_refresh t = t.push_workspaces_refresh (Some ())
let next_workspaces_refresh t = Lwt_stream.get t.workspaces_refresh_stream
let request_open_loc t loc = t.push_open_loc (Some loc)
let next_open_loc t = Lwt_stream.get t.open_loc_stream

let set_connection t conn =
  (match (conn : Connection.t) with
   | Disconnected ->
     t.jobs_map <- Job_id_map.empty;
     Lwd.set t.jobs [];
     set_rpc_health t Unknown;
     set_server_info t None;
     set_concurrency t None
   | Waiting _ | Connected -> ());
  Lwd.set t.connection conn
;;

let set_progress t progress =
  (match (progress : Progress.t) with
   | In_progress { run; started_at; action_duration; _ } ->
     t.last_in_progress
     <- Some
          { run = Option.map run ~f:Trace_event.Run_id.of_int
          ; started_at = Option.map started_at ~f:Time.of_epoch_secs
          ; action_duration = Time.Span.of_secs action_duration
          }
   | Success | Failed ->
     (match t.last_in_progress with
      | None -> ()
      | Some { run; started_at; action_duration } ->
        let now = Lwd.peek t.now in
        let duration =
          Option.map started_at ~f:(fun started ->
            Time.Span.max Time.Span.zero (Time.diff now started))
        in
        Lwd.set t.last_completed (Some { run; duration; action_duration });
        t.last_in_progress <- None)
   | Waiting | Interrupted -> t.last_in_progress <- None);
  Lwd.set t.progress progress
;;

let apply_diagnostics t events =
  let mode, map =
    List.fold_left
      events
      ~init:(`Add_only [], t.diagnostics_map)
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
  t.diagnostics_map <- map;
  Lwd.set t.diagnostics (Diagnostic_id.Map.values map);
  match mode with
  | `Add_only diags -> `Add_only (List.rev diags)
  | `Refresh -> `Refresh
;;

let apply_jobs t events =
  let map =
    List.fold_left events ~init:t.jobs_map ~f:(fun acc event ->
      match (event : Job.Event.t) with
      | Start job -> Job_id_map.set acc (Job.id job) job
      | Stop id -> Job_id_map.remove acc id)
  in
  t.jobs_map <- map;
  Lwd.set t.jobs (Job_id_map.values map)
;;

let clear_rpc_state t =
  t.diagnostics_map <- Diagnostic_id.Map.empty;
  t.jobs_map <- Job_id_map.empty;
  t.last_in_progress <- None;
  Lwd.set t.last_completed None;
  Lwd.set t.diagnostics [];
  Lwd.set t.jobs [];
  Lwd.set t.progress Progress.Waiting;
  if not (String.Set.is_empty (Lwd.peek t.promoted_files))
  then Lwd.set t.promoted_files String.Set.empty;
  set_rpc_health t Unknown;
  set_server_info t None;
  set_concurrency t None;
  Queue.clear t.action_queue;
  t.server_info_refresh_pending <- false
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

let truncate_rounds rounds =
  match List.truncate ~max_length:max_build_rounds rounds with
  | `Truncated rounds | `Not_truncated rounds -> rounds
;;

let update_build_rounds t rounds (event : Trace_event.t) =
  match event.kind with
  | File_watcher (Event { path = Some path; _ }) ->
    t.pending_triggers
    <- add_unique_capped ~max_len:max_round_items t.pending_triggers path;
    rounds, false
  | Build_start { run_id = Some run_id; restart; maxrss } ->
    let triggers = t.pending_triggers in
    t.pending_triggers <- [];
    let rounds =
      match rounds with
      | ({ Build_round.status = Running; _ } as head) :: rest
        when Trace_event.Run_id.equal head.run_id run_id ->
        let updated : Build_round.t =
          { head with
            restarts = (if restart then head.restarts + 1 else head.restarts)
          ; triggers =
              add_all_unique_capped ~max_len:max_round_items head.triggers triggers
          ; maxrss =
              (match maxrss with
               | Some _ -> maxrss
               | None -> head.maxrss)
          }
        in
        updated :: rest
      | _ ->
        let round = Build_round.empty ~run_id ~triggers ~maxrss in
        let round = if restart then { round with restarts = 1 } else round in
        truncate_rounds (round :: rounds)
    in
    rounds, true
  | Build_restart { run_id; reasons } ->
    (match rounds with
     | (head : Build_round.t) :: rest
       when match run_id with
            | None -> true
            | Some id -> Trace_event.Run_id.equal head.run_id id ->
       let updated : Build_round.t =
         { head with
           restarts = head.restarts + 1
         ; reasons = add_all_unique_capped ~max_len:max_round_items head.reasons reasons
         }
       in
       updated :: rest, true
     | _ -> rounds, false)
  | Build_finish { run_id; stats; maxrss } ->
    let apply_finish (base : Build_round.t) : Build_round.t =
      { base with
        status = Finished { dur = event.dur; stats }
      ; maxrss =
          (match maxrss with
           | Some _ -> maxrss
           | None -> base.maxrss)
      }
    in
    (match rounds, run_id with
     | (head : Build_round.t) :: rest, Some id
       when Trace_event.Run_id.equal head.run_id id -> apply_finish head :: rest, true
     | (head : Build_round.t) :: rest, None -> apply_finish head :: rest, true
     | _, Some id ->
       let triggers = t.pending_triggers in
       t.pending_triggers <- [];
       let base = Build_round.empty ~run_id:id ~triggers ~maxrss in
       truncate_rounds (apply_finish base :: rounds), true
     | [], None -> [], false)
  | _ -> rounds, false
;;

let insert_slow_action slowest (item : Slow_action.t) =
  let rec insert remaining acc = function
    | _ when remaining <= 0 -> slowest, false
    | [] -> List.rev (item :: acc), true
    | (x : Slow_action.t) :: xs ->
      (match Time.Span.compare item.dur x.dur with
       | Gt ->
         let tail =
           match List.truncate ~max_length:(remaining - 1) (x :: xs) with
           | `Truncated ys | `Not_truncated ys -> ys
         in
         List.rev_append acc (item :: tail), true
       | Lt | Eq -> insert (remaining - 1) (x :: acc) xs)
  in
  insert max_slowest_actions [] slowest
;;

let format_full_cmd prog args =
  match args with
  | [] -> prog
  | args -> prog ^ " " ^ String.concat ~sep:" " args
;;

let update_process_tracking t active slowest (event : Trace_event.t) =
  match event.kind with
  | Process_start { pid = Some pid; dir; categories; target_files; queued; job_slots; _ }
    ->
    let active =
      if Int.Map.cardinal active >= max_active_processes then Int.Map.empty else active
    in
    let info : Active_process.t =
      { pid; dir; categories; target_files; queued; job_slots }
    in
    Int.Map.set active (Pid.to_int pid) info, slowest, true, false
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
    let active, active_changed =
      match pid with
      | Some pid when Int.Map.mem active (Pid.to_int pid) ->
        Int.Map.remove active (Pid.to_int pid), true
      | _ -> active, false
    in
    let slowest, slow_changed =
      match event.dur with
      | Some dur when Time.Span.to_ns dur > 0 ->
        let id = t.next_slow_action_id in
        t.next_slow_action_id <- id + 1;
        let cpu =
          match user_cpu, system_cpu with
          | Some u, Some s ->
            Some (Time.Span.of_ns (Time.Span.to_ns u + Time.Span.to_ns s))
          | Some u, None -> Some u
          | None, Some s -> Some s
          | None, None -> None
        in
        let label =
          match target_files with
          | first :: _ -> Printf.sprintf "%s -> %s" (Filename.basename prog) first
          | [] -> Filename.basename prog
        in
        let item : Slow_action.t =
          { id
          ; kind =
              Process
                { command = format_full_cmd prog args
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
      | _ -> slowest, false
    in
    active, slowest, active_changed, slow_changed
  | Sandbox { op; loc; dir; _ } ->
    (match event.dur with
     | Some dur when Time.Span.to_ns dur > 0 ->
       let id = t.next_slow_action_id in
       t.next_slow_action_id <- id + 1;
       let label =
         match loc with
         | Some loc -> Printf.sprintf "sandbox/%s (%s)" op loc
         | None -> Printf.sprintf "sandbox/%s" op
       in
       let item : Slow_action.t = { id; kind = Sandbox; label; dir; dur } in
       let slowest, slow_changed = insert_slow_action slowest item in
       active, slowest, false, slow_changed
     | _ -> active, slowest, false, false)
  | Build_finish _ ->
    if Int.Map.is_empty active
    then active, slowest, false, false
    else Int.Map.empty, slowest, true, false
  | _ -> active, slowest, false, false
;;

let add_trace_events t = function
  | [] -> ()
  | new_events ->
    let ( events
        , summary
        , rounds
        , rounds_changed
        , promoted
        , promoted_changed
        , active
        , active_changed
        , slowest
        , slow_changed )
      =
      List.fold_left
        new_events
        ~init:
          ( Lwd.peek t.trace_events
          , Lwd.peek t.trace_summary
          , Lwd.peek t.build_rounds
          , false
          , Lwd.peek t.promoted_files
          , false
          , Lwd.peek t.active_processes
          , false
          , Lwd.peek t.slowest_actions
          , false )
        ~f:
          (fun
            ( events
            , (s : Trace_summary.t)
            , rounds
            , rounds_changed
            , promoted
            , promoted_changed
            , active
            , active_changed
            , slowest
            , slow_changed )
            (event : Trace_event.t) ->
          let cache_stats =
            match event.kind with
            | Cache_hit _ ->
              let prev = Option.value s.cache_stats ~default:{ hits = 0; misses = 0 } in
              Some { prev with hits = prev.hits + 1 }
            | Cache_miss _ ->
              let prev = Option.value s.cache_stats ~default:{ hits = 0; misses = 0 } in
              Some { prev with misses = prev.misses + 1 }
            | _ -> s.cache_stats
          in
          let last_heap =
            match event.kind with
            | Gc { heap = Some _ as h; _ } -> h
            | _ -> s.last_heap
          in
          let last_maxrss =
            match event.kind with
            | Build_start { maxrss = Some _ as r; _ }
            | Build_finish { maxrss = Some _ as r; _ } -> r
            | _ -> s.last_maxrss
          in
          let watcher_warning =
            match event.kind with
            | File_watcher (Warning w) -> Some w
            | _ -> s.watcher_warning
          in
          let server_info =
            match event.kind with
            | Config_init { version; pid; root; argv } ->
              Some { Trace_summary.version; pid; root; argv }
            | _ -> s.server_info
          in
          let rounds, r_changed = update_build_rounds t rounds event in
          let promoted, p_changed =
            match event.kind with
            | Promote { how = Some "staged"; _ } -> promoted, false
            | Promote { dst = Some dst; _ } ->
              if String.Set.mem promoted dst
              then promoted, false
              else String.Set.add promoted dst, true
            | Build_start _ ->
              if String.Set.is_empty promoted
              then promoted, false
              else String.Set.empty, true
            | _ -> promoted, false
          in
          let active, slowest, a_changed, s_changed =
            update_process_tracking t active slowest event
          in
          let summary : Trace_summary.t =
            { s with
              total_events = s.total_events + 1
            ; cache_stats
            ; last_heap
            ; last_maxrss
            ; watcher_warning
            ; server_info
            }
          in
          ( event :: events
          , summary
          , rounds
          , rounds_changed || r_changed
          , promoted
          , promoted_changed || p_changed
          , active
          , active_changed || a_changed
          , slowest
          , slow_changed || s_changed ))
    in
    let events =
      match List.truncate ~max_length:max_trace_events events with
      | `Truncated events | `Not_truncated events -> events
    in
    Lwd.set t.trace_events events;
    Lwd.set t.trace_summary summary;
    if rounds_changed then Lwd.set t.build_rounds rounds;
    if promoted_changed then Lwd.set t.promoted_files promoted;
    if active_changed then Lwd.set t.active_processes active;
    if slow_changed then Lwd.set t.slowest_actions slowest
;;

let set_active_tab t tab = Lwd.set t.active_tab tab
let next_tab t = Lwd.set t.active_tab (Tab.next (Lwd.peek t.active_tab))
let previous_tab t = Lwd.set t.active_tab (Tab.previous (Lwd.peek t.active_tab))
let set_now t now = Lwd.set t.now now
let current_diagnostics t = Diagnostic_id.Map.values t.diagnostics_map
let current_job_count t = Job_id_map.cardinal t.jobs_map

let is_in_progress t =
  match Lwd.peek t.progress with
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
  let run_s =
    Option.map run ~f:(fun r -> Printf.sprintf "[#%d]" (Trace_event.Run_id.to_int r))
  in
  List.filter_opt [ duration_s; parallelism_s; run_s ]
;;

let progress_status
      ~complete
      ~remaining
      ~failed
      ~running_jobs
      ~goals
      ~run
      ~started_at
      ~action_duration
      ~now
  =
  let total = complete + remaining in
  let percent = if total = 0 then 0 else 100 * complete / total in
  let failed_str = if failed = 0 then "" else Printf.sprintf " (failed: %d)" failed in
  let goals_s = if goals > 1 then Some (Printf.sprintf "[%d goals]" goals) else None in
  let duration =
    Option.map started_at ~f:(fun s -> Time.Span.max Time.Span.zero (Time.diff now s))
  in
  let extras =
    List.filter_opt [ goals_s ] @ format_timing_sections ~run ~duration ~action_duration
  in
  let suffix =
    match extras with
    | [] -> ""
    | parts -> " " ^ String.concat ~sep:" " parts
  in
  Printf.sprintf
    "Done: %d%% (%d/%d, %d left)%s (jobs: %d)%s"
    percent
    complete
    total
    remaining
    failed_str
    running_jobs
    suffix
;;

let waiting_for_file_system_changes ~completed_suffix message =
  match completed_suffix with
  | "" -> Pp.seq message (Pp.verbatim ", waiting for filesystem changes...")
  | suffix ->
    Pp.seq message (Pp.verbatim (", waiting for filesystem changes... " ^ suffix))
;;

let had_errors count =
  match count with
  | 0 -> Pp.verbatim "Build failed"
  | 1 -> Pp.verbatim "Had 1 error"
  | n -> Pp.textf "Had %d errors" n
;;

let completed_suffix ~include_timing last_completed =
  if not include_timing
  then ""
  else (
    match last_completed with
    | None -> ""
    | Some { run; duration; action_duration } ->
      format_timing_sections ~run ~duration ~action_duration |> String.concat ~sep:" ")
;;

let rpc_health_suffix ~include_timing health =
  if not include_timing
  then Pp.nop
  else (
    match (health : Rpc_health.t) with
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
        (Pp.verbatim (Printf.sprintf " [rpc: unresponsive (%ds)]" pending_secs)))
;;

let concurrency_suffix ~include_timing = function
  | Some concurrency when include_timing ->
    Pp.verbatim (Printf.sprintf " [-j %d]" concurrency)
  | _ -> Pp.nop
;;

let format_status_from
      ~animate_waiting
      ~include_timing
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
      if include_timing && workspace_count > 0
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
        let jobs = max running_jobs job_count in
        Pp.verbatim
          (progress_status
             ~complete
             ~remaining
             ~failed
             ~running_jobs:jobs
             ~goals
             ~run:(Option.map run ~f:Trace_event.Run_id.of_int)
             ~started_at:(Option.map started_at ~f:Time.of_epoch_secs)
             ~action_duration:(Time.Span.of_secs action_duration)
             ~now)
      | Interrupted -> Pp.verbatim "Restarting current build..."
      | Success ->
        let completed_suffix = completed_suffix ~include_timing last_completed in
        Pp.tag User_message.Style.Success (Pp.verbatim "Success")
        |> waiting_for_file_system_changes ~completed_suffix
      | Failed ->
        let completed_suffix = completed_suffix ~include_timing last_completed in
        Pp.tag User_message.Style.Error (had_errors diagnostic_count)
        |> waiting_for_file_system_changes ~completed_suffix
    in
    Pp.seq
      base
      (Pp.seq
         (concurrency_suffix ~include_timing concurrency)
         (rpc_health_suffix ~include_timing rpc_health))
;;

let status_pp t =
  let open Lwd_syntax in
  let+ connection = Lwd.get t.connection
  and+ progress = Lwd.get t.progress
  and+ diagnostics = Lwd.get t.diagnostics
  and+ jobs = Lwd.get t.jobs
  and+ workspaces = Lwd.get t.workspaces
  and+ last_completed = Lwd.get t.last_completed
  and+ rpc_health = Lwd.get t.rpc_health
  and+ concurrency = Lwd.get t.concurrency
  and+ now = Lwd.get t.now in
  format_status_from
    ~animate_waiting:true
    ~include_timing:true
    ~connection
    ~progress
    ~diagnostic_count:(List.length diagnostics)
    ~job_count:(List.length jobs)
    ~workspace_count:(List.length workspaces)
    ~last_completed
    ~rpc_health
    ~concurrency
    ~now
;;

let progress_fraction t =
  let open Lwd_syntax in
  let+ connection = Lwd.get t.connection
  and+ progress = Lwd.get t.progress in
  match connection, progress with
  | Connected, Progress.In_progress { complete; remaining; _ } ->
    let total = complete + remaining in
    if total > 0 then Some (float_of_int complete /. float_of_int total) else None
  | _, _ -> None
;;

let format_status_plain t =
  format_status_from
    ~animate_waiting:false
    ~include_timing:false
    ~connection:(Lwd.peek t.connection)
    ~progress:(Lwd.peek t.progress)
    ~diagnostic_count:(Diagnostic_id.Map.cardinal t.diagnostics_map)
    ~job_count:(Job_id_map.cardinal t.jobs_map)
    ~workspace_count:0
    ~last_completed:(Lwd.peek t.last_completed)
    ~rpc_health:Rpc_health.Unknown
    ~concurrency:None
    ~now:(Lwd.peek t.now)
;;
