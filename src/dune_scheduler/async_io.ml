open Stdune
open Fiber.O
open Types
include Types.Async_io

let filter_queue q ~f =
  let new_q = Queue.create () in
  Queue.iter q ~f:(fun x -> if f x then Queue.push new_q x);
  new_q
;;

let wakeup_loop t = Lev.Async.send t.wakeup t.loop

let retire_watcher t fd ({ io; _ } as watcher : watcher) =
  if Lev.Io.is_active io then Lev.Io.stop io t.loop;
  Table.remove t.watchers fd;
  t.retired <- watcher :: t.retired
;;

let retire_timer t id ({ watcher; _ } as timer : timer) =
  Option.iter watcher ~f:(fun watcher ->
    if Lev.Timer.is_active watcher then Lev.Timer.stop watcher t.loop;
    t.retired_timers <- watcher :: t.retired_timers);
  timer.ready <- false;
  timer.watcher <- None;
  Table.remove t.timers id
;;

let destroy_retired_watchers_locked t =
  let pending, ready =
    List.fold_left
      t.retired
      ~init:([], [])
      ~f:(fun (pending, ready) ({ io; _ } as watcher) ->
        if Lev.Io.is_pending io
        then watcher :: pending, ready
        else pending, watcher :: ready)
  in
  t.retired <- pending;
  List.iter ready ~f:(fun { io; _ } -> Lev.Io.destroy io)
;;

let destroy_retired_timers_locked t =
  let pending, ready =
    List.fold_left t.retired_timers ~init:([], []) ~f:(fun (pending, ready) timer ->
      if Lev.Timer.is_pending timer
      then timer :: pending, ready
      else pending, timer :: ready)
  in
  t.retired_timers <- pending;
  List.iter ready ~f:Lev.Timer.destroy
;;

let remove_task_from_waiters waiters task =
  List.iter task.fds ~f:(fun fd ->
    match Table.find waiters fd with
    | None -> ()
    | Some q ->
      let new_q =
        filter_queue q ~f:(fun (Task (t, _)) -> not (Task_id.equal t.id task.id))
      in
      if Queue.is_empty new_q then Table.remove waiters fd else Table.set waiters fd new_q)
;;

type ready_task = Ready_task : ('a, 'label) task * 'label * Fd.t -> ready_task

let pop_ready_task fd waiters queue acc =
  match Queue.pop queue with
  | None -> acc
  | Some (Task (task, label)) ->
    task.status <- `Filled;
    remove_task_from_waiters waiters task;
    Ready_task (task, label, fd) :: acc
;;

let run_ready_tasks ready_tasks fills =
  List.fold_left ready_tasks ~init:fills ~f:(fun fills (Ready_task (task, label, fd)) ->
    let result =
      try Ok (task.job label fd) with
      | exn -> Error (`Exn exn)
    in
    Fiber.Fill (task.ivar, result) :: fills)
;;

let rec drain_cancel waiters q acc =
  match Queue.pop q with
  | None -> acc
  | Some (Task (task, _)) ->
    task.status <- `Filled;
    remove_task_from_waiters waiters task;
    drain_cancel waiters q (Fiber.Fill (task.ivar, Error `Cancelled) :: acc)
;;

let maybe_cancel table fd acc =
  match Table.find table fd with
  | None -> acc
  | Some q ->
    Table.remove table fd;
    drain_cancel table q acc
;;

let add_desired desired fd event =
  let events =
    match Table.find desired fd with
    | None -> Lev.Io.Event.Set.create ()
    | Some events -> events
  in
  Table.set desired fd (Lev.Io.Event.Set.add events event)
;;

let mark_ready watcher ready =
  if Lev.Io.Event.Set.mem ready Read then watcher.read_ready <- true;
  if Lev.Io.Event.Set.mem ready Write then watcher.write_ready <- true
;;

let service_ready_timer t ({ id; ivar; ready; watcher; _ } as timer : timer) fills =
  match timer.status, ready, watcher with
  | `Filled, _, _ | `Waiting, false, _ -> fills
  | `Waiting, true, None -> assert false
  | `Waiting, true, Some watcher ->
    timer.ready <- false;
    timer.status <- `Filled;
    timer.watcher <- None;
    Table.remove t.timers id;
    t.retired_timers <- watcher :: t.retired_timers;
    Fiber.Fill (ivar, Ok ()) :: fills
;;

let start_timer_locked t ({ after; _ } as timer : timer) =
  let watcher = Lev.Timer.create ~after (fun _watcher -> timer.ready <- true) in
  timer.watcher <- Some watcher;
  Lev.Timer.start watcher t.loop
;;

let pop_ready_waiters waiters fd ready_tasks =
  match Table.find waiters fd with
  | None -> ready_tasks
  | Some q ->
    let ready_tasks = pop_ready_task fd waiters q ready_tasks in
    if Queue.is_empty q then Table.remove waiters fd;
    ready_tasks
;;

let timers_by_wakeup_order t =
  Table.values t.timers
  |> List.sort ~compare:(fun a b ->
    match Time.compare a.deadline b.deadline with
    | Eq -> Task_id.compare a.id b.id
    | order -> order)
;;

let pop_ready_watchers_locked t =
  List.fold_left (Table.to_list t.watchers) ~init:[] ~f:(fun ready_tasks (fd, watcher) ->
    let ready_tasks =
      if watcher.read_ready
      then pop_ready_waiters t.readers fd ready_tasks
      else ready_tasks
    in
    let ready_tasks =
      if watcher.write_ready
      then pop_ready_waiters t.writers fd ready_tasks
      else ready_tasks
    in
    watcher.read_ready <- false;
    watcher.write_ready <- false;
    ready_tasks)
;;

let service_ready_timers_locked t fills =
  timers_by_wakeup_order t |> List.fold_right ~init:fills ~f:(service_ready_timer t)
;;

let sync_watchers_locked t =
  let desired = Table.create (module Fd) 16 in
  List.iter (Table.keys t.readers) ~f:(fun fd -> add_desired desired fd Read);
  List.iter (Table.keys t.writers) ~f:(fun fd -> add_desired desired fd Write);
  List.iter (Table.keys t.watchers) ~f:(fun fd ->
    match Table.find t.watchers fd, Table.find desired fd with
    | None, _ -> ()
    | Some watcher, None -> retire_watcher t fd watcher
    | Some watcher, Some events ->
      if not (Lev.Io.Event.Set.equal watcher.events events)
      then (
        if Lev.Io.is_active watcher.io then Lev.Io.stop watcher.io t.loop;
        Lev.Io.modify watcher.io events;
        Lev.Io.start watcher.io t.loop;
        watcher.events <- events));
  List.iter (Table.keys desired) ~f:(fun fd ->
    match Table.find t.watchers fd with
    | Some _ -> ()
    | None ->
      let events =
        match Table.find desired fd with
        | Some events -> events
        | None -> assert false
      in
      let watcher_ref = ref None in
      let io =
        Lev.Io.create
          (fun _ _ ready ->
             Option.iter !watcher_ref ~f:(fun watcher -> mark_ready watcher ready))
          (Fd.unsafe_to_unix_file_descr fd)
          events
      in
      let watcher = { io; events; read_ready = false; write_ready = false } in
      watcher_ref := Some watcher;
      Lev.Io.start io t.loop;
      Table.add_exn t.watchers fd watcher)
;;

let sync_timers_locked t =
  timers_by_wakeup_order t
  |> List.iter ~f:(fun (timer : timer) ->
    match timer.status with
    | `Filled -> retire_timer t timer.id timer
    | `Waiting ->
      (match timer.watcher with
       | Some _ -> ()
       | None -> start_timer_locked t timer))
;;

let process_closures_locked t fills =
  match Table.to_list t.to_close with
  | [] -> fills
  | to_close ->
    Table.clear t.to_close;
    List.fold_left to_close ~init:fills ~f:(fun fills (fd, request) ->
      Option.iter (Table.find t.watchers fd) ~f:(retire_watcher t fd);
      Fd.close fd;
      let fills = maybe_cancel t.readers fd fills in
      let fills = maybe_cancel t.writers fd fills in
      Fiber.Fill (request, ()) :: fills)
;;

module Task = struct
  type 'a t =
    | User_task : ('a, 'label) task -> 'a t
    | Timer_task : timer -> unit t

  let await : type a. a t -> (a, [ `Cancelled | `Exn of exn ]) result Fiber.t = function
    | User_task task -> Fiber.Ivar.read task.ivar
    | Timer_task timer -> Fiber.Ivar.read timer.ivar
  ;;

  let cancel : type a. a t -> unit Fiber.t =
    let cancel_fd_task (t : (_, _) task) =
      Mutex.protect t.select.mutex (fun () ->
        match t.status with
        | `Filled -> Fiber.return ()
        | `Waiting ->
          let table =
            match t.what with
            | `Read -> t.select.readers
            | `Write -> t.select.writers
          in
          remove_task_from_waiters table t;
          wakeup_loop t.select;
          t.status <- `Filled;
          Fiber.Ivar.fill t.ivar (Error `Cancelled))
    in
    let cancel_timer_task (t : timer) =
      Mutex.protect t.select.mutex (fun () ->
        match t.status with
        | `Filled -> Fiber.return ()
        | `Waiting ->
          retire_timer t.select t.id t;
          wakeup_loop t.select;
          t.status <- `Filled;
          Fiber.Ivar.fill t.ivar (Error `Cancelled))
    in
    function
    | User_task t -> cancel_fd_task t
    | Timer_task t -> cancel_timer_task t
  ;;
end

let destroy_loop_resources_locked t =
  if not t.destroyed
  then
    Exn.try_all
      [ (fun () ->
          List.iter (Table.to_list t.watchers) ~f:(fun (fd, watcher) ->
            retire_watcher t fd watcher))
      ; (fun () ->
          List.iter (Table.to_list t.timers) ~f:(fun (id, timer) ->
            retire_timer t id timer))
      ; (fun () ->
          List.iter t.retired ~f:(fun { io; _ } -> Lev.Io.destroy io);
          t.retired <- [])
      ; (fun () ->
          List.iter t.retired_timers ~f:Lev.Timer.destroy;
          t.retired_timers <- [])
      ; (fun () ->
          Table.clear t.readers;
          Table.clear t.writers;
          Table.clear t.to_close)
      ; (fun () ->
          if Lev.Async.is_active t.wakeup then Lev.Async.stop t.wakeup t.loop;
          Lev.Async.destroy t.wakeup)
      ; (fun () -> Lev.Loop.destroy t.loop)
      ; (fun () -> t.destroyed <- true)
      ]
;;

let shutdown t =
  let thread =
    Mutex.protect t.mutex (fun () ->
      if t.destroyed || t.shutting_down
      then None
      else (
        t.shutting_down <- true;
        if t.started
        then (
          wakeup_loop t;
          let thread = t.thread in
          t.thread <- None;
          t.started <- false;
          thread)
        else (
          destroy_loop_resources_locked t;
          None)))
  in
  Option.iter thread ~f:Thread.join
;;

let start ~name t =
  Thread0.spawn ~name (fun () ->
    let rec loop () =
      ignore
        (Lev.Loop.run t.loop Lev.Loop.Once : [ `No_more_active_watchers | `Otherwise ]);
      let shutting_down, fills, ready_tasks =
        Mutex.protect t.mutex (fun () ->
          let fills = process_closures_locked t [] in
          if t.shutting_down
          then true, fills, []
          else (
            let ready_tasks = pop_ready_watchers_locked t in
            let fills = service_ready_timers_locked t fills in
            sync_watchers_locked t;
            sync_timers_locked t;
            destroy_retired_watchers_locked t;
            destroy_retired_timers_locked t;
            false, fills, ready_tasks))
      in
      let fills = run_ready_tasks ready_tasks fills in
      Event.Queue.send_worker_tasks_completed t.scheduler_queue fills;
      if not shutting_down then loop ()
    in
    Exn.protect ~f:loop ~finally:(fun () ->
      Mutex.protect t.mutex (fun () -> destroy_loop_resources_locked t)))
;;

let ensure_running_locked t =
  if t.destroyed then Code_error.raise "cannot use async io after shutdown" [];
  if not t.started
  then (
    t.thread <- Some (start ~name:"async-io" t);
    t.started <- true)
;;

let sleep t after =
  let timer =
    Mutex.protect t.mutex (fun () ->
      ensure_running_locked t;
      let deadline = Time.add (Time.now ()) after in
      let timer =
        { ivar = Fiber.Ivar.create ()
        ; after
        ; deadline
        ; select = t
        ; id = Task_id.gen ()
        ; watcher = None
        ; ready = false
        ; status = `Waiting
        }
      in
      Table.add_exn t.timers timer.id timer;
      wakeup_loop t;
      timer)
  in
  Task.Timer_task timer
;;

let create scheduler_queue =
  let loop = Lev.Loop.create () in
  let watchers = Table.create (module Fd) 16 in
  let wakeup = Lev.Async.create (fun _ -> ()) in
  let t =
    { readers = Table.create (module Fd) 64
    ; writers = Table.create (module Fd) 64
    ; to_close = Table.create (module Fd) 16
    ; mutex = Mutex.create ()
    ; scheduler_queue
    ; loop
    ; wakeup
    ; watchers
    ; retired = []
    ; timers = Table.create (module Task_id) 16
    ; retired_timers = []
    ; thread = None
    ; started = false
    ; shutting_down = false
    ; destroyed = false
    }
  in
  Lev.Async.start wakeup loop;
  t
;;

let with_ f =
  let t = Types.Scheduler.t () in
  let t = t.async_io in
  Mutex.protect t.mutex (fun () ->
    ensure_running_locked t;
    f t)
;;

let close fd =
  let to_cancel =
    with_ (fun t ->
      match Table.find t.to_close fd with
      | Some ivar -> `Wait ivar
      | None ->
        let ivar = Fiber.Ivar.create () in
        Table.add_exn t.to_close fd ivar;
        let to_cancel = maybe_cancel t.readers fd [] in
        let to_cancel = maybe_cancel t.writers fd to_cancel in
        wakeup_loop t;
        `Cancel (ivar, to_cancel))
  in
  match to_cancel with
  | `Wait ivar -> Fiber.Ivar.read ivar
  | `Cancel (ivar, to_cancel) ->
    let* () =
      Fiber.parallel_iter to_cancel ~f:(fun (Fiber.Fill (ivar, v)) ->
        Fiber.Ivar.fill ivar v)
    in
    Fiber.Ivar.read ivar
;;

let ready_one (type a label) (fds : (label * Fd.t) list) what ~f:job : a Task.t =
  with_
  @@ fun t ->
  let ivar = Fiber.Ivar.create () in
  let table =
    match what with
    | `Read -> t.readers
    | `Write -> t.writers
  in
  let queues =
    List.map fds ~f:(fun (label, fd) ->
      let q = Table.find_or_add table fd ~f:(fun _ -> Queue.create ()) in
      label, q)
  in
  let task =
    { ivar
    ; select = t
    ; job
    ; what
    ; id = Task_id.gen ()
    ; fds = List.map fds ~f:snd
    ; status = `Waiting
    }
  in
  List.iter queues ~f:(fun (label, q) -> Queue.push q (Task (task, label)));
  wakeup_loop t;
  Task.User_task task
;;

let ready fd what ~f:job = ready_one [ (), fd ] what ~f:(fun () _fd -> job ())

let rec with_retry_fd f fd =
  match f () with
  | () -> Fiber.return (Ok ())
  | exception Unix.Unix_error (EWOULDBLOCK, x, y) when Sys.win32 ->
    Fiber.return (Error (`Unix (Unix.EINPROGRESS, x, y)))
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _) ->
    let task = ready fd `Write ~f:Fun.id in
    Task.await task
    >>= (function
     | Ok () -> with_retry_fd f fd
     | Error `Cancelled as e -> Fiber.return e
     | Error (`Exn exn) ->
       Code_error.raise "unexpected exception in Async_io.ready" [ "exn", Exn.to_dyn exn ])
  | exception Unix.Unix_error (err, x, y) -> Fiber.return (Error (`Unix (err, x, y)))
;;

let connect f fd socket =
  let* () = Fiber.return () in
  with_retry_fd (fun () -> f fd socket) fd
  >>= function
  | Ok () -> Fiber.return (Ok ())
  | Error (`Unix (Unix.EISCONN, _, _)) when Sys.win32 -> Fiber.return (Ok ())
  | Error (`Unix (EINPROGRESS, _, _)) ->
    let task =
      ready fd `Write ~f:(fun () ->
        Unix.getsockopt_error (Fd.unsafe_to_unix_file_descr fd))
    in
    Task.await task
    >>| (function
     | Error _ as e -> e
     | Ok None -> Ok ()
     | Ok (Some err) -> Error (`Exn (Unix.Unix_error (err, "connect", ""))))
  | Error (`Unix (e, x, y)) -> Fiber.return @@ Error (`Exn (Unix.Unix_error (e, x, y)))
  | Error `Cancelled as e -> Fiber.return e
;;
