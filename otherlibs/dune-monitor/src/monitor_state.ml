open Import
module Diagnostic = Dune_rpc.Private.Diagnostic
module Job = Dune_rpc.Private.Job
module Progress = Dune_rpc.Private.Progress

module Diagnostic_id_map = Map.Make (struct
    include Diagnostic.Id

    let to_dyn t = Dyn.int (Diagnostic.Id.hash t)
  end)

module Job_id_map = Map.Make (struct
    include Job.Id

    let to_dyn t = Dyn.int (Job.Id.hash t)
  end)

module Tab = struct
  type t =
    | Diagnostics
    | Jobs
    | Trace

  let equal a b =
    match a, b with
    | Diagnostics, Diagnostics | Jobs, Jobs | Trace, Trace -> true
    | _, _ -> false
  ;;

  let next = function
    | Diagnostics -> Jobs
    | Jobs -> Trace
    | Trace -> Diagnostics
  ;;

  let label = function
    | Diagnostics -> "Diagnostics"
    | Jobs -> "Jobs"
    | Trace -> "Trace"
  ;;
end

module Connection = struct
  type t =
    | Waiting of int
    | Connected
    | Disconnected
end

module Trace_summary = struct
  type t =
    { total_events : int
    ; cache_hits : int
    ; cache_misses : int
    ; last_heap_words : int option
    ; trace_path : string option
    }

  let empty =
    { total_events = 0
    ; cache_hits = 0
    ; cache_misses = 0
    ; last_heap_words = None
    ; trace_path = None
    }
  ;;
end

let max_trace_events = 500

type t =
  { connection : Connection.t Lwd.var
  ; progress : Progress.t Lwd.var
  ; mutable diagnostics_map : Diagnostic.t Diagnostic_id_map.t
  ; diagnostics : Diagnostic.t list Lwd.var
  ; mutable jobs_map : Job.t Job_id_map.t
  ; jobs : Job.t list Lwd.var
  ; trace_events : Trace_event.t list Lwd.var
  ; trace_summary : Trace_summary.t Lwd.var
  ; active_tab : Tab.t Lwd.var
  ; now : float Lwd.var
  }

let create () =
  { connection = Lwd.var (Connection.Waiting 0)
  ; progress = Lwd.var Progress.Waiting
  ; diagnostics_map = Diagnostic_id_map.empty
  ; diagnostics = Lwd.var []
  ; jobs_map = Job_id_map.empty
  ; jobs = Lwd.var []
  ; trace_events = Lwd.var []
  ; trace_summary = Lwd.var Trace_summary.empty
  ; active_tab = Lwd.var Tab.Diagnostics
  ; now = Lwd.var (Unix.gettimeofday ())
  }
;;

let diagnostics t = Lwd.get t.diagnostics
let jobs t = Lwd.get t.jobs
let trace_events t = Lwd.get t.trace_events
let trace_summary t = Lwd.get t.trace_summary
let active_tab t = Lwd.get t.active_tab
let now t = Lwd.get t.now

let set_connection t conn =
  (match (conn : Connection.t) with
   | Disconnected ->
     t.jobs_map <- Job_id_map.empty;
     Lwd.set t.jobs []
   | Waiting _ | Connected -> ());
  Lwd.set t.connection conn
;;

let set_progress t progress = Lwd.set t.progress progress

let apply_diagnostics t events =
  let mode, map =
    List.fold_left
      events
      ~init:(`Add_only [], t.diagnostics_map)
      ~f:(fun (mode, acc) event ->
        match (event : Diagnostic.Event.t) with
        | Remove diag -> `Refresh, Diagnostic_id_map.remove acc diag.id
        | Add diag ->
          let mode =
            match mode with
            | `Add_only diags -> `Add_only (diag :: diags)
            | `Refresh -> `Refresh
          in
          mode, Diagnostic_id_map.set acc diag.id diag)
  in
  t.diagnostics_map <- map;
  Lwd.set t.diagnostics (Diagnostic_id_map.values map);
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
  t.diagnostics_map <- Diagnostic_id_map.empty;
  t.jobs_map <- Job_id_map.empty;
  Lwd.set t.diagnostics [];
  Lwd.set t.jobs [];
  Lwd.set t.progress Progress.Waiting
;;

let set_trace_path t trace_path =
  let summary = Lwd.peek t.trace_summary in
  Lwd.set t.trace_summary { summary with trace_path }
;;

let reset_trace t =
  let summary = Lwd.peek t.trace_summary in
  Lwd.set t.trace_events [];
  Lwd.set t.trace_summary { Trace_summary.empty with trace_path = summary.trace_path }
;;

let add_trace_events t = function
  | [] -> ()
  | new_events ->
    let events, summary =
      List.fold_left
        new_events
        ~init:(Lwd.peek t.trace_events, Lwd.peek t.trace_summary)
        ~f:(fun (events, (s : Trace_summary.t)) (event : Trace_event.t) ->
          let cache_hits, cache_misses =
            match event.kind with
            | Cache { hit = true; _ } -> s.cache_hits + 1, s.cache_misses
            | Cache { hit = false; _ } -> s.cache_hits, s.cache_misses + 1
            | _ -> s.cache_hits, s.cache_misses
          in
          let last_heap_words =
            match event.kind with
            | Gc { heap_words = Some _ as h; _ } -> h
            | _ -> s.last_heap_words
          in
          let summary : Trace_summary.t =
            { s with
              total_events = s.total_events + 1
            ; cache_hits
            ; cache_misses
            ; last_heap_words
            }
          in
          event :: events, summary)
    in
    let events =
      match List.truncate ~max_length:max_trace_events events with
      | `Truncated events | `Not_truncated events -> events
    in
    Lwd.set t.trace_events events;
    Lwd.set t.trace_summary summary
;;

let set_active_tab t tab = Lwd.set t.active_tab tab
let next_tab t = Lwd.set t.active_tab (Tab.next (Lwd.peek t.active_tab))
let set_now t now = Lwd.set t.now now
let current_diagnostics t = Diagnostic_id_map.values t.diagnostics_map
let current_job_count t = Job_id_map.cardinal t.jobs_map

let progress_status ~complete ~remaining ~failed ~running_jobs =
  let total = complete + remaining in
  let percent = if total = 0 then 0 else 100 * complete / total in
  let failed_str = if failed = 0 then "" else Printf.sprintf " (failed: %d)" failed in
  Printf.sprintf
    "Done: %d%% (%d/%d, %d left)%s (jobs: %d)"
    percent
    complete
    total
    remaining
    failed_str
    running_jobs
;;

let waiting_for_file_system_changes message =
  Pp.seq message (Pp.verbatim ", waiting for filesystem changes...")
;;

let had_errors count =
  match count with
  | 0 -> Pp.verbatim "Build failed"
  | 1 -> Pp.verbatim "Had 1 error"
  | n -> Pp.textf "Had %d errors" n
;;

let format_status_from ~animate_waiting ~connection ~progress ~diagnostic_count ~job_count
  =
  match (connection : Connection.t) with
  | Waiting i ->
    let dots = if animate_waiting then String.make (i mod 4) '.' else "..." in
    Pp.verbatim ("Waiting for RPC server" ^ dots)
  | Disconnected ->
    Pp.tag User_message.Style.Error (Pp.verbatim "Lost connection to server.")
  | Connected ->
    (match (progress : Progress.t) with
     | Waiting -> Pp.verbatim "Initializing..."
     | In_progress { complete; remaining; failed; running_jobs; _ } ->
       let jobs = max running_jobs job_count in
       Pp.verbatim (progress_status ~complete ~remaining ~failed ~running_jobs:jobs)
     | Interrupted -> Pp.verbatim "Restarting current build..."
     | Success ->
       Pp.tag User_message.Style.Success (Pp.verbatim "Success")
       |> waiting_for_file_system_changes
     | Failed ->
       Pp.tag User_message.Style.Error (had_errors diagnostic_count)
       |> waiting_for_file_system_changes)
;;

let status_pp t =
  let open Lwd_syntax in
  let+ connection = Lwd.get t.connection
  and+ progress = Lwd.get t.progress
  and+ diagnostics = Lwd.get t.diagnostics
  and+ jobs = Lwd.get t.jobs in
  format_status_from
    ~animate_waiting:true
    ~connection
    ~progress
    ~diagnostic_count:(List.length diagnostics)
    ~job_count:(List.length jobs)
;;

let format_status_plain t =
  format_status_from
    ~animate_waiting:false
    ~connection:(Lwd.peek t.connection)
    ~progress:(Lwd.peek t.progress)
    ~diagnostic_count:(Diagnostic_id_map.cardinal t.diagnostics_map)
    ~job_count:(Job_id_map.cardinal t.jobs_map)
;;
