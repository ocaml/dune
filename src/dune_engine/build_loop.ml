open Import
open Fiber.O
module Trigger = Fiber.Trigger

type active_build =
  { process : Process.Build.t
  ; request : Build_system.Request.t
  }

type status =
  | (* We are not doing a build. Just accumulating invalidations until the next
       build starts. *)
    Standing_by
  | (* Running a build *) Building of active_build
  | (* Cancellation requested. Build jobs are immediately rejected in this
       state *)
    Restarting_build of active_build

module Rpc_request_id = struct
  module T = struct
    type t =
      { session_id : Rpc.Server.Session.Id.t
      ; request_id : Dune_rpc.Id.t
      }

    let repr =
      Repr.record
        "Rpc_request_id.t"
        [ Repr.field "session_id" Repr.int ~get:(fun t ->
            Rpc.Server.Session.Id.to_int t.session_id)
        ; Repr.field "request_id" Dune_rpc.Id.repr ~get:(fun t -> t.request_id)
        ]
    ;;

    include Repr.Poly (struct
        type nonrec t = t

        let repr = repr
      end)

    let create ~session_id ~request_id = { session_id; request_id }
    let session_id t = t.session_id
    let to_dyn = Repr.to_dyn repr
  end

  include T
  module C = Comparable.Make (T)
  module Map = C.Map
end

type t =
  { mutable status : status
  ; mutable pending_reset : Memo.Invalidation.t option
  ; mutable pending_clear_details : string list option
    (* Saved [details_hum] when [pending_reset] is applied by [run_memo] rather
       than a build, so the next build still reports the reason to
       [Console.maybe_clear_screen]. *)
  ; mutable watch_restart_started_at : Time.t option
  ; mutable status_overlay : Console.Status_line.overlay option
  ; mutable build_duration_section : Console.Status_line.section option
  ; file_event_debouncer : Debouncer.t
  ; mutable wakeup : Trigger.t
  ; mutable wakeup_generation : int
  ; mutable input_change_generation : int
    (* Incremented whenever an invalidation is recorded. This lets waiters
       distinguish input changes from other wakeups. *)
  ; mutable next_run_id : int
  ; mutable rpc_requests : Build_system.Request.Goal.t Rpc_request_id.Map.t
  ; mutable current_build_started_at : Time.t option
  ; memo_queries : int Fiber.Svar.t
  ; memo_resetting : bool Fiber.Svar.t
  ; mutable state : [ `Awaiting_init | `Init ]
  }

let clear_status_overlay t =
  Option.iter t.status_overlay ~f:Console.Status_line.remove_overlay;
  t.status_overlay <- None
;;

let set_status_overlay t message =
  clear_status_overlay t;
  t.status_overlay <- Some (Console.Status_line.add_overlay message)
;;

let clear_build_duration_section t =
  Option.iter t.build_duration_section ~f:Console.Status_line.remove_section;
  t.build_duration_section <- None
;;

let set_build_duration_section t message =
  clear_build_duration_section t;
  t.build_duration_section <- Some (Console.Status_line.add_section message)
;;

let build_timing_status (run_id : Run_id.t) ~goals ~build_duration ~action_duration =
  let timing = Build_timing.format ~build_duration ~action_duration in
  let timing =
    match run_id with
    | Batch -> timing
    | Watch run -> sprintf "%s [%d]" timing run
  in
  match goals with
  | 0 | 1 -> Pp.text timing
  | goals -> Pp.textf "%s [%d goals]" timing goals
;;

let build_finish t (build_result : Build_outcome.t) =
  let message =
    match build_result with
    | Success -> Pp.tag User_message.Style.Success (Pp.verbatim "Success")
    | Failure _ ->
      let failure_message =
        match
          Build_system_error.(
            Id.Map.cardinal (Set.current (Fiber.Svar.read Build_system.errors)))
        with
        | 1 -> Pp.textf "Had 1 error"
        | n -> Pp.textf "Had %d errors" n
      in
      Pp.tag User_message.Style.Error failure_message
  in
  set_status_overlay
    t
    (Constant (Pp.seq message (Pp.verbatim ", waiting for filesystem changes...")))
;;

let invalidation_of_file_events events =
  List.fold_left events ~init:Memo.Invalidation.empty ~f:(fun acc event ->
    Memo.Invalidation.combine
      acc
      (match (event : Event.File_watcher_event.t) with
       | Fs_memo_event event -> Fs_memo.handle_fs_event event
       | Queue_overflow -> Fs_memo.handle_queue_overflow ()))
;;

let next_watch_run_id t =
  let run_id = Run_id.Watch t.next_run_id in
  t.next_run_id <- t.next_run_id + 1;
  run_id
;;

let trigger_wakeup t =
  t.wakeup_generation <- t.wakeup_generation + 1;
  Trigger.trigger t.wakeup
;;

let add_pending_reset t invalidation =
  t.pending_reset
  <- Some
       (match t.pending_reset with
        | None -> invalidation
        | Some pending -> Memo.Invalidation.combine pending invalidation)
;;

let request_rebuild_due_to_rpc_request t =
  let* () = Fiber.return () in
  let* () =
    match t.status with
    | Restarting_build _ | Standing_by -> Fiber.return ()
    | Building active ->
      t.status <- Restarting_build active;
      if Option.is_none t.pending_reset
      then t.pending_reset <- Some Memo.Invalidation.empty;
      Fiber.Cancel.fire (Process.Build.cancellation active.process)
  in
  trigger_wakeup t
;;

let request_restart t invalidation =
  let* () = Fiber.return () in
  if Memo.Invalidation.is_empty invalidation
  then Fiber.return ()
  else (
    let now = Time.now () in
    if Option.is_none t.watch_restart_started_at
    then t.watch_restart_started_at <- Some now;
    add_pending_reset t invalidation;
    t.input_change_generation <- t.input_change_generation + 1;
    (match t.status with
     | Building { request; process = _ } | Restarting_build { request; process = _ } ->
       Build_system.Request.cancel_completion request
     | Standing_by -> ());
    let* () =
      match t.status with
      | Restarting_build _ -> Fiber.return ()
      | Standing_by ->
        if not (Debouncer.is_pending t.file_event_debouncer) then clear_status_overlay t;
        Fiber.return ()
      | Building active ->
        set_status_overlay
          t
          (Live
             (fun () ->
               Pp.textf "Restarting current build... %s" (Build_timing.format_now now)));
        t.status <- Restarting_build active;
        let+ () = Fiber.Cancel.fire (Process.Build.cancellation active.process) in
        Dune_trace.emit Build (fun () ->
          Dune_trace.Event.watch_build_restart
            ~run_id:(Process.Build.run_id active.process |> Run_id.to_int)
            ~reasons:(Memo.Invalidation.details_hum ~max_elements:max_int invalidation)
            ~at:now)
    in
    trigger_wakeup t)
;;

let simulate_file_watcher_queue_overflow t =
  ignore (Debouncer.push t.file_event_debouncer : _);
  request_restart
    t
    (invalidation_of_file_events [ Event.File_watcher_event.Queue_overflow ])
;;

let file_event_debounce_interval =
  Config.make
    ~name:"file_event_debounce"
    ~default:(Time.Span.of_secs 0.1)
    ~of_string:(fun value ->
      match Float.of_string value with
      | Some secs when secs >= 0. -> Ok (Time.Span.of_secs secs)
      | Some _ | None -> Error "expected a non-negative number of seconds")
;;

let wait_for_file_event_debounce t =
  let started_at = Time.now () in
  set_status_overlay
    t
    (Live
       (fun () ->
         Pp.textf
           "Waiting for filesystem changes to settle... %s"
           (Build_timing.format_now started_at)));
  let rec loop () =
    match Debouncer.latest t.file_event_debouncer with
    | None -> Fiber.return ()
    | Some token ->
      let* () = Scheduler.sleep (Config.get file_event_debounce_interval) in
      ignore (Debouncer.take_if_latest t.file_event_debouncer token : bool);
      loop ()
  in
  Fiber.finalize_now loop ~finally:(fun () -> clear_status_overlay t)
;;

let flush_file_watcher t =
  let* () = Scheduler.flush_file_watcher () in
  wait_for_file_event_debounce t
;;

let handle_file_event_batch t events =
  let invalidation = invalidation_of_file_events events in
  let () =
    let invalidation_empty = Memo.Invalidation.is_empty invalidation in
    let pending_before = Debouncer.is_pending t.file_event_debouncer in
    if (not invalidation_empty) || pending_before
    then (
      if pending_before
      then
        Dune_trace.emit File_watcher (fun () ->
          let files =
            List.filter_map events ~f:(fun event ->
              match (event : Event.File_watcher_event.t) with
              | Queue_overflow -> None
              | Fs_memo_event { path; kind } -> Some (path, kind))
          in
          Dune_trace.File_watcher_event.debounce_extend ~files ~invalidation_empty);
      ignore (Debouncer.push t.file_event_debouncer : _))
  in
  request_restart t invalidation
;;

let rec handle_file_events t ~closing file_watcher =
  let* events = File_watcher.read file_watcher in
  match !closing, events with
  | true, _ -> Fiber.return ()
  | false, None ->
    Dune_util.Report_error.report_exception
      (User_error.E (User_error.make [ Pp.text "File watcher terminated unexpectedly." ]));
    Scheduler.shutdown `Failure;
    Fiber.return ()
  | false, Some events ->
    let* () = handle_file_event_batch t events in
    handle_file_events t ~closing file_watcher
;;

let create () =
  { status = Standing_by
  ; pending_reset = None
  ; pending_clear_details = None
  ; watch_restart_started_at = None
  ; status_overlay = None
  ; build_duration_section = None
  ; file_event_debouncer = Debouncer.create ()
  ; wakeup = Trigger.create ()
  ; wakeup_generation = 0
  ; input_change_generation = 0
  ; next_run_id = 1
  ; rpc_requests = Rpc_request_id.Map.empty
  ; current_build_started_at = None
  ; memo_queries = Fiber.Svar.create 0
  ; memo_resetting = Fiber.Svar.create false
  ; state = `Awaiting_init
  }
;;

let with_memo_reset_lock t f =
  let* () = Fiber.Svar.wait t.memo_resetting ~until:not in
  let* () = Fiber.Svar.write t.memo_resetting true in
  Fiber.finalize
    ~finally:(fun () -> Fiber.Svar.write t.memo_resetting false)
    (fun () ->
       let+ () = Fiber.Svar.wait t.memo_queries ~until:(Int.equal 0) in
       f ())
;;

let apply_pending_reset_for_build t =
  let details_hum =
    match t.pending_reset with
    | None -> t.pending_clear_details
    | Some invalidation ->
      t.pending_reset <- None;
      Memo.reset invalidation;
      if Memo.Invalidation.is_empty invalidation
      then t.pending_clear_details
      else Some (Memo.Invalidation.details_hum invalidation)
  in
  t.pending_clear_details <- None;
  Option.iter details_hum ~f:(fun details_hum -> Console.maybe_clear_screen ~details_hum)
;;

let apply_pending_reset_for_query t =
  match t.status, t.pending_reset with
  | Standing_by, Some invalidation ->
    t.pending_reset <- None;
    if not (Memo.Invalidation.is_empty invalidation)
    then t.pending_clear_details <- Some (Memo.Invalidation.details_hum invalidation);
    Memo.reset invalidation
  | Standing_by, None | Building _, _ | Restarting_build _, _ -> ()
;;

let rec acquire_memo_query t =
  let* () = Fiber.Svar.wait t.memo_resetting ~until:not in
  match t.status, t.pending_reset with
  | Standing_by, Some _ ->
    let* () = with_memo_reset_lock t (fun () -> apply_pending_reset_for_query t) in
    acquire_memo_query t
  | Standing_by, None ->
    let count = Fiber.Svar.read t.memo_queries in
    if count = 0 then Memo.reset_if_necessary Memo.Invalidation.empty;
    Fiber.Svar.write t.memo_queries (count + 1)
  | Building _, _ | Restarting_build _, _ ->
    let count = Fiber.Svar.read t.memo_queries in
    Fiber.Svar.write t.memo_queries (count + 1)
;;

let run_memo t memo =
  let* () = acquire_memo_query t in
  Fiber.finalize
    ~finally:(fun () ->
      let count = Fiber.Svar.read t.memo_queries in
      Fiber.Svar.write t.memo_queries (count - 1))
    (fun () ->
       Memo.run_with_error_handler
         ~handle_error_no_raise:(fun _exn -> Fiber.return ())
         (fun () -> memo))
;;

let run t f =
  let* () = Fiber.return () in
  (match t.state with
   | `Awaiting_init -> t.state <- `Init
   | `Init -> Code_error.raise "may not run a build loop more than once" []);
  match Scheduler.file_watcher () with
  | None ->
    ignore (Fs_memo.init ~dune_file_watcher:None : Memo.Invalidation.t);
    Fiber.finalize_now f ~finally:(fun () ->
      Exn.try_all
        [ (fun () -> clear_status_overlay t); (fun () -> clear_build_duration_section t) ])
  | Some file_watcher ->
    let* () =
      with_memo_reset_lock t (fun () ->
        Fs_memo.init ~dune_file_watcher:(Some file_watcher) |> Memo.reset)
    in
    let closing = ref false in
    Fiber.fork_and_join_unit
      (fun () -> handle_file_events t ~closing file_watcher)
      (fun () ->
         Fiber.finalize_now f ~finally:(fun () ->
           Exn.try_all
             [ (fun () -> clear_status_overlay t)
             ; (fun () -> clear_build_duration_section t)
             ; (fun () ->
                 closing := true;
                 File_watcher.close file_watcher)
             ]))
;;

let reset_wakeup t =
  let previous_wakeup = t.wakeup in
  t.wakeup <- Trigger.create ();
  (* Wake waiters on the previous trigger generation. Replacing the trigger lets
     waiters observe only changes that happen after their current wait point. *)
  Trigger.trigger previous_wakeup
;;

let all_rpc_requests_finished t =
  Rpc_request_id.Map.to_list t.rpc_requests
  |> List.for_all ~f:(fun (_, request) -> Build_system.Request.Goal.is_finished request)
;;

let run_current_build t ~action_runner ~run_id ~finish_when_rpc_requests_finished ~request
  =
  let build_start_wakeup_generation = t.wakeup_generation in
  let* () = reset_wakeup t in
  let process =
    Process.Build.create ~action_runner ~run_id ~cancellation:(Fiber.Cancel.create ())
  in
  let* restart_started_at, build_start_input_change_generation =
    with_memo_reset_lock t (fun () ->
      (match t.status with
       | Building _ -> assert false
       | Standing_by | Restarting_build _ -> ());
      apply_pending_reset_for_build t;
      let restart_started_at = t.watch_restart_started_at in
      let build_start_input_change_generation = t.input_change_generation in
      t.status <- Building { process; request };
      restart_started_at, build_start_input_change_generation)
  in
  let build_started_at = Time.now () in
  let goals = Build_system.Request.number_of_goals request in
  clear_status_overlay t;
  set_build_duration_section
    t
    (Live
       (fun () ->
         build_timing_status
           run_id
           ~goals
           ~build_duration:(Time.diff (Time.now ()) build_started_at)
           ~action_duration:(Metrics.Build.action_duration ())));
  t.current_build_started_at <- Some build_started_at;
  let* outcome =
    Fiber.finalize_now
      (fun () ->
         Build_system.run_build_requests
           ?restart_started_at
           ~build_started_at
           ~build:process
           request)
      ~finally:(fun () -> t.current_build_started_at <- None)
  in
  let+ () = Scheduler.cleanup_subreaper_child_processes () in
  let build_duration = Time.diff (Time.now ()) build_started_at in
  let action_duration = Metrics.Build.action_duration () in
  let next =
    match t.status with
    | Restarting_build _
      when finish_when_rpc_requests_finished && all_rpc_requests_finished t ->
      t.status <- Standing_by;
      t.watch_restart_started_at <- None;
      `Done
    | Restarting_build _ ->
      t.status <- Standing_by;
      `Restart
    | Standing_by | Building _ ->
      t.status <- Standing_by;
      t.watch_restart_started_at <- None;
      `Done
  in
  (match next with
   | `Restart -> ()
   | `Done ->
     set_build_duration_section
       t
       (Constant (build_timing_status run_id ~goals ~build_duration ~action_duration)));
  outcome, next, build_start_input_change_generation, build_start_wakeup_generation
;;

let rec wait_for_wakeup_after t wakeup_generation =
  let* () = Fiber.return () in
  if t.wakeup_generation <> wakeup_generation
  then Fiber.return ()
  else (
    let wakeup = t.wakeup in
    let* () = Trigger.wait wakeup in
    wait_for_wakeup_after t wakeup_generation)
;;

let cancel_rpc_requests t ~f =
  let* () = Fiber.return () in
  match
    Rpc_request_id.Map.to_list t.rpc_requests
    |> List.filter ~f:(fun (id, request) -> f id request)
  with
  | [] -> Fiber.return ()
  | to_cancel ->
    List.iter to_cancel ~f:(fun (id, _) ->
      t.rpc_requests <- Rpc_request_id.Map.remove t.rpc_requests id);
    let to_cancel_unfinished =
      List.filter to_cancel ~f:(fun (_, request) ->
        not (Build_system.Request.Goal.is_finished request))
    in
    let* () =
      Fiber.parallel_iter to_cancel_unfinished ~f:(fun (_, request) ->
        Build_system.Request.Goal.complete request (Failure []))
    in
    if List.is_empty to_cancel_unfinished
    then Fiber.return ()
    else request_rebuild_due_to_rpc_request t
;;

let cancel_rpc_request t ~session_id ~request_id =
  let id = Rpc_request_id.create ~session_id ~request_id in
  cancel_rpc_requests t ~f:(fun request_id _ -> Rpc_request_id.equal request_id id)
;;

let cancel_rpc_requests_by_session t ~session_id =
  cancel_rpc_requests t ~f:(fun id _ ->
    Rpc.Server.Session.Id.equal (Rpc_request_id.session_id id) session_id)
;;

let cancel_all_rpc_requests t = cancel_rpc_requests t ~f:(fun _ _ -> true)

let current_run_id t =
  match t.status with
  | Standing_by -> None
  | Building { process; request = _ } | Restarting_build { process; request = _ } ->
    Some (Process.Build.run_id process)
;;

let current_build_started_at t = t.current_build_started_at

let goals_count t =
  match t.status with
  | Standing_by -> 0
  | Building { request; process = _ } | Restarting_build { request; process = _ } ->
    Build_system.Request.number_of_goals request
;;

let submit_rpc_request t ~session_id ~request_id ~build =
  let request = Build_system.Request.Goal.create build in
  let id = Rpc_request_id.create ~session_id ~request_id in
  let* () = Fiber.return () in
  (match Rpc_request_id.Map.find t.rpc_requests id with
   | Some _ ->
     Code_error.raise
       "RPC build request with this id is already active"
       [ "id", Rpc_request_id.to_dyn id ]
   | None -> t.rpc_requests <- Rpc_request_id.Map.add_exn t.rpc_requests id request);
  let* () = request_rebuild_due_to_rpc_request t in
  let+ outcome = Build_system.Request.Goal.await request in
  t.rpc_requests <- Rpc_request_id.Map.remove t.rpc_requests id;
  outcome
;;

type rpc_poll_iter_result =
  { wakeup_generation : int
  ; sticky_built_at : int option
  }

let rpc_poll_iter t ~action_runner ~sticky_goal ~sticky_built_at =
  let rec loop ~sticky_built_at =
    Rpc_request_id.Map.to_list t.rpc_requests
    |> List.iter ~f:(fun (id, request) ->
      if Build_system.Request.Goal.is_finished request
      then t.rpc_requests <- Rpc_request_id.Map.remove t.rpc_requests id);
    let rpc_requests = Rpc_request_id.Map.to_list t.rpc_requests in
    let sticky_goal_to_build =
      match sticky_goal with
      | None -> None
      | Some sticky_goal ->
        let has_rpc_requests = not (List.is_empty rpc_requests) in
        (match sticky_built_at with
         | Some generation
           when (not has_rpc_requests) && Int.equal generation t.input_change_generation
           -> None
         | None | Some _ -> Some sticky_goal)
    in
    let should_wait_for_debounce = Debouncer.is_pending t.file_event_debouncer in
    match should_wait_for_debounce, sticky_goal_to_build, rpc_requests with
    | true, _, _ ->
      (* Wait for a quiet period before starting the next build. Otherwise, an
         editor save implemented as delete/create can make us observe the
         source tree between the two events. *)
      let* () = wait_for_file_event_debounce t in
      loop ~sticky_built_at
    | false, None, [] ->
      (match t.status with
       | Restarting_build _ ->
         t.status <- Standing_by;
         t.watch_restart_started_at <- None
       | Standing_by | Building _ -> ());
      let* () = reset_wakeup t in
      Fiber.return { wakeup_generation = t.wakeup_generation; sticky_built_at }
    | false, _, _ ->
      let* res, next, input_change_generation, wakeup_generation =
        let request =
          Build_system.Request.create
            (let rpc_requests_in_build = List.map rpc_requests ~f:snd in
             match sticky_goal_to_build with
             | None -> rpc_requests_in_build
             | Some sticky_goal ->
               Build_system.Request.Goal.create sticky_goal :: rpc_requests_in_build)
        in
        let run_id = next_watch_run_id t in
        let finish_when_rpc_requests_finished = Option.is_none sticky_goal_to_build in
        run_current_build
          t
          ~action_runner
          ~run_id
          ~finish_when_rpc_requests_finished
          ~request
      in
      (match next with
       | `Restart ->
         let sticky_built_at =
           match sticky_goal_to_build, res with
           | Some _, Ok () -> Some input_change_generation
           | None, _ | Some _, Error `Already_reported -> sticky_built_at
         in
         loop ~sticky_built_at
       | `Done ->
         let+ () =
           let outcome =
             match res with
             | Ok () -> Build_outcome.Success
             | Error `Already_reported ->
               Failure
                 (Fiber.Svar.read Build_system.errors
                  |> Build_system_error.Set.current
                  |> Build_system_error.Id.Map.values)
           in
           let* () =
             Fiber.sequential_iter rpc_requests ~f:(fun (id, request) ->
               t.rpc_requests <- Rpc_request_id.Map.remove t.rpc_requests id;
               Build_system.Request.Goal.complete request outcome)
           in
           build_finish t outcome;
           Fiber.return ()
         in
         { wakeup_generation
         ; sticky_built_at =
             (if Option.is_some sticky_goal_to_build
              then Some input_change_generation
              else sticky_built_at)
         })
  in
  loop ~sticky_built_at
;;

let poll t ~action_runner ~sticky_goal =
  let rec loop ~sticky_built_at =
    let* { wakeup_generation; sticky_built_at } =
      rpc_poll_iter t ~action_runner ~sticky_goal ~sticky_built_at
    in
    (* Work we're allowed to do between successive polling iterations. this work
   should be fast and never fail (within reason) *)
    Dune_trace.emit ~buffered:true Scheduler Dune_trace.Event.scheduler_idle;
    Dune_trace.emit_runtime ();
    Dune_trace.flush ();
    let* () = wait_for_wakeup_after t wakeup_generation in
    loop ~sticky_built_at
  in
  loop ~sticky_built_at:None
;;
