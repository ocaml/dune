open Stdune
open Fiber.O
open Types
include Types.Async_io

let mark_task_filled_locked (task : _ task) =
  match task.status with
  | Waiting -> task.status <- Filled
  | Filled ->
    Code_error.raise "async io task already filled" [ "id", Task_id.to_dyn task.id ]
;;

let wakeup_loop (t : t) =
  match t.state with
  | Init { wakeup; loop } | Running ({ wakeup; loop }, _) | Shutting_down { wakeup; loop }
    -> Lev.Async.send wakeup loop
  | Destroyed -> ()
;;

let retire_watcher t loop fd ({ io; _ } : watcher) =
  Lev.Io.stop io loop;
  Lev.Io.destroy io;
  Table.remove t.watchers fd
;;

let retire_timer_on_destroy_locked t loop (timer : timer) =
  (match timer.state with
   | Pending -> timer.state <- Aborted
   | Armed watcher ->
     Lev.Timer.stop watcher loop;
     Lev.Timer.destroy watcher;
     timer.state <- Aborted
   | Cancelling watcher ->
     Lev.Timer.stop watcher loop;
     Lev.Timer.destroy watcher;
     timer.state <- Done
   | Aborted | Done ->
     Code_error.raise
       "unexpected async io timer state during shutdown"
       [ "id", Task_id.to_dyn timer.id ]);
  Table.remove t.timers timer.id
;;

let remove_task_from_fd waiters fd task_id =
  match Table.find waiters fd with
  | None ->
    Code_error.raise
      "async io task missing from waiter table"
      [ "id", Task_id.to_dyn task_id; "fd", Fd.to_dyn fd ]
  | Some q ->
    let removed = ref false in
    let new_q = Queue.create () in
    Queue.iter q ~f:(fun (Task (t, _) as entry) ->
      if Task_id.equal t.id task_id then removed := true else Queue.push new_q entry);
    if not !removed
    then
      Code_error.raise
        "async io task missing from fd waiter queue"
        [ "id", Task_id.to_dyn task_id; "fd", Fd.to_dyn fd ];
    if Queue.is_empty new_q then Table.remove waiters fd else Table.set waiters fd new_q
;;

let remove_task_from_waiters waiters task =
  List.iter task.fds ~f:(fun fd -> remove_task_from_fd waiters fd task.id)
;;

let cleanup_other_fds waiters ~except task =
  List.iter task.fds ~f:(fun fd ->
    if not (Fd.equal fd except) then remove_task_from_fd waiters fd task.id)
;;

let complete_task fd waiters task res acc =
  mark_task_filled_locked task;
  cleanup_other_fds waiters ~except:fd task;
  Fiber.Fill (task.ivar, res) :: acc
;;

let drain_until_ready fd waiters queue acc =
  match Queue.pop queue with
  | None -> acc
  | Some (Task (task, value)) -> complete_task fd waiters task (Ok value) acc
;;

let rec drain_ready fd waiters q acc =
  match Queue.pop q with
  | None -> acc
  | Some (Task (task, value)) ->
    drain_ready fd waiters q (complete_task fd waiters task (Ok value) acc)
;;

let rec drain_cancel fd waiters q acc =
  match Queue.pop q with
  | None -> acc
  | Some (Task (task, _)) ->
    drain_cancel fd waiters q (complete_task fd waiters task (Error `Cancelled) acc)
;;

let maybe_cancel table fd acc =
  match Table.find table fd with
  | None -> acc
  | Some q ->
    Table.remove table fd;
    drain_cancel fd table q acc
;;

let compare_timers (a : timer) (b : timer) =
  match Time.compare a.deadline b.deadline with
  | Eq -> Task_id.compare a.id b.id
  | order -> order
;;

let service_ready_timer t loop ({ id; ivar; _ } as timer : timer) fills =
  match timer.state with
  | Cancelling _ -> fills
  | Armed watcher ->
    Lev.Timer.stop watcher loop;
    Lev.Timer.destroy watcher;
    timer.state <- Done;
    Table.remove t.timers id;
    Fiber.Fill (ivar, Ok ()) :: fills
  | Pending | Aborted | Done ->
    Code_error.raise "unexpected async io ready timer state" [ "id", Task_id.to_dyn id ]
;;

let start_timer_locked t loop ({ after; _ } as timer : timer) =
  let watcher =
    Lev.Timer.create ~after (fun _watcher -> t.ready_timers <- timer :: t.ready_timers)
  in
  timer.state <- Armed watcher;
  Lev.Timer.start watcher loop
;;

let service_waiters waiters fd fills =
  match Table.find waiters fd with
  | None -> fills
  | Some q ->
    let fills = drain_until_ready fd waiters q fills in
    if Queue.is_empty q then Table.remove waiters fd;
    fills
;;

let service_all_waiters waiters fd fills =
  match Table.find waiters fd with
  | None -> fills
  | Some q ->
    Table.remove waiters fd;
    drain_ready fd waiters q fills
;;

let service_ready_watchers_locked t loop fills =
  match t.ready_fds with
  | [] -> fills
  | ready_fds ->
    t.ready_fds <- [];
    List.fold_left ready_fds ~init:fills ~f:(fun fills (fd, ready) ->
      match Table.find t.watchers fd with
      | None -> fills
      | Some watcher when not (Lev.Io.is_active watcher.io) ->
        let fills = service_all_waiters t.readers fd fills in
        let fills = service_all_waiters t.writers fd fills in
        retire_watcher t loop fd watcher;
        fills
      | Some _ ->
        let fills =
          if Lev.Io.Event.Set.mem ready Read
          then service_waiters t.readers fd fills
          else fills
        in
        if Lev.Io.Event.Set.mem ready Write
        then service_waiters t.writers fd fills
        else fills)
;;

let service_ready_timers_locked t loop fills =
  let ready = t.ready_timers in
  t.ready_timers <- [];
  match ready with
  | [] -> fills
  | [ timer ] -> service_ready_timer t loop timer fills
  | _ ->
    List.sort ready ~compare:(fun a b -> compare_timers b a)
    |> List.fold_left ~init:fills ~f:(fun fills timer ->
      service_ready_timer t loop timer fills)
;;

let add_watcher_locked t loop fd ~read ~write =
  let events = Lev.Io.Event.Set.create ~read ~write () in
  let io =
    Lev.Io.create (fun _ _ ready -> t.ready_fds <- (fd, ready) :: t.ready_fds) fd events
  in
  Lev.Io.start io loop;
  Table.add_exn t.watchers fd { io; events }
;;

let sync_watchers_locked t loop =
  Table.filteri_inplace t.watchers ~f:(fun ~key:fd ~data:watcher ->
    let read = Table.mem t.readers fd in
    let write = Table.mem t.writers fd in
    if (not read) && not write
    then (
      Lev.Io.stop watcher.io loop;
      Lev.Io.destroy watcher.io;
      false)
    else (
      let events = Lev.Io.Event.Set.create ~read ~write () in
      if not (Lev.Io.Event.Set.equal watcher.events events)
      then (
        Lev.Io.stop watcher.io loop;
        Lev.Io.modify watcher.io events;
        Lev.Io.start watcher.io loop;
        watcher.events <- events);
      true));
  Table.iteri t.readers ~f:(fun fd _ ->
    if not (Table.mem t.watchers fd)
    then add_watcher_locked t loop fd ~read:true ~write:(Table.mem t.writers fd));
  Table.iteri t.writers ~f:(fun fd _ ->
    if not (Table.mem t.watchers fd)
    then add_watcher_locked t loop fd ~read:false ~write:true)
;;

let sync_timers_locked t loop =
  Table.filteri_inplace t.timers ~f:(fun ~key:_ ~data:(timer : timer) ->
    match timer.state with
    | Pending ->
      start_timer_locked t loop timer;
      true
    | Armed _ -> true
    | Cancelling watcher ->
      Lev.Timer.stop watcher loop;
      Lev.Timer.destroy watcher;
      timer.state <- Done;
      false
    | Aborted | Done ->
      Code_error.raise
        "completed timer still in timer table"
        [ "id", Task_id.to_dyn timer.id ])
;;

let process_closures_locked t loop fills =
  match Table.to_list t.to_close with
  | [] -> fills
  | to_close ->
    Table.clear t.to_close;
    List.fold_left to_close ~init:fills ~f:(fun fills (fd, request) ->
      Option.iter (Table.find t.watchers fd) ~f:(retire_watcher t loop fd);
      Fd.close fd;
      let fills = maybe_cancel t.readers fd fills in
      let fills = maybe_cancel t.writers fd fills in
      Fiber.Fill (request, ()) :: fills)
;;

module Task = struct
  type 'a t =
    | User_task : 'a task -> 'a t
    | Timer_task : timer -> unit t

  let await : type a. a t -> (a, [ `Cancelled ]) result Fiber.t = function
    | User_task task -> Fiber.Ivar.read task.ivar
    | Timer_task timer -> Fiber.Ivar.read timer.ivar
  ;;

  let cancel : type a. a t -> unit Fiber.t =
    let cancel_fd_task (t : _ task) =
      Mutex.protect t.select.mutex (fun () ->
        match t.status with
        | Filled -> Fiber.return ()
        | Waiting ->
          (match t.select.state with
           | Destroyed -> ()
           | Init _ | Running _ | Shutting_down _ ->
             let table =
               match t.what with
               | `Read -> t.select.readers
               | `Write -> t.select.writers
             in
             remove_task_from_waiters table t;
             wakeup_loop t.select);
          mark_task_filled_locked t;
          Fiber.Ivar.fill t.ivar (Error `Cancelled))
    in
    let cancel_timer_task (t : timer) =
      Mutex.protect t.select.mutex (fun () ->
        match t.state with
        | Done | Cancelling _ -> Fiber.return ()
        | Aborted ->
          t.state <- Done;
          Fiber.Ivar.fill t.ivar (Error `Cancelled)
        | Pending ->
          t.state <- Done;
          Table.remove t.select.timers t.id;
          Fiber.Ivar.fill t.ivar (Error `Cancelled)
        | Armed watcher ->
          t.state <- Cancelling watcher;
          wakeup_loop t.select;
          Fiber.Ivar.fill t.ivar (Error `Cancelled))
    in
    function
    | User_task t -> cancel_fd_task t
    | Timer_task t -> cancel_timer_task t
  ;;
end

let destroy_loop_resources_locked (t : t) { loop; wakeup } =
  match t.state with
  | Destroyed -> ()
  | Init _ | Running _ | Shutting_down _ ->
    Exn.try_all
      [ (fun () ->
          List.iter (Table.to_list t.watchers) ~f:(fun (fd, watcher) ->
            retire_watcher t loop fd watcher))
      ; (fun () ->
          List.iter (Table.to_list t.timers) ~f:(fun (_id, timer) ->
            retire_timer_on_destroy_locked t loop timer))
      ; (fun () ->
          t.ready_fds <- [];
          t.ready_timers <- [];
          Table.clear t.readers;
          Table.clear t.writers;
          Table.clear t.to_close)
      ; (fun () ->
          Lev.Async.stop wakeup loop;
          Lev.Async.destroy wakeup)
      ; (fun () -> Lev.Loop.destroy loop)
      ; (fun () -> t.state <- Destroyed)
      ]
;;

let shutdown (t : t) =
  let thread =
    Mutex.protect t.mutex (fun () ->
      match t.state with
      | Destroyed | Shutting_down _ -> None
      | Init resources ->
        destroy_loop_resources_locked t resources;
        None
      | Running (resources, thread) ->
        t.state <- Shutting_down resources;
        Lev.Async.send resources.wakeup resources.loop;
        Some thread)
  in
  Option.iter thread ~f:Thread.join
;;

let start ~name (t : t) ({ loop; _ } as resources) =
  Thread0.spawn ~name (fun () ->
    let rec run () =
      ignore (Lev.Loop.run loop Lev.Loop.Once : [ `No_more_active_watchers | `Otherwise ]);
      let shutting_down, fills =
        Mutex.protect t.mutex (fun () ->
          let fills = process_closures_locked t loop [] in
          match t.state with
          | Shutting_down _ -> true, fills
          | Running _ ->
            let fills = service_ready_watchers_locked t loop fills in
            let fills = service_ready_timers_locked t loop fills in
            sync_watchers_locked t loop;
            sync_timers_locked t loop;
            false, fills
          | Init _ | Destroyed ->
            Code_error.raise "async io loop thread running in invalid state" [])
      in
      Event.Queue.send_worker_tasks_completed t.scheduler_queue fills;
      if not shutting_down then run ()
    in
    Exn.protect ~f:run ~finally:(fun () ->
      Mutex.protect t.mutex (fun () -> destroy_loop_resources_locked t resources)))
;;

let ensure_running_locked (t : t) =
  match t.state with
  | Running _ -> ()
  | Init resources -> t.state <- Running (resources, start ~name:"async-io" t resources)
  | Shutting_down _ | Destroyed ->
    Code_error.raise "cannot use async io after shutdown" []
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
        ; state = Pending
        }
      in
      Table.add_exn t.timers timer.id timer;
      wakeup_loop t;
      timer)
  in
  Task.Timer_task timer
;;

let create scheduler_queue =
  (* The pipe must exist before libev opens its sockets. If it was created after
     they are closed, it could reuse the handle of a socket that Winsock still
     lists, and [WSACleanup] would block on it at exit. *)
  Signal_watcher.ensure_windows_pipe ();
  let loop = Lev.Loop.create () in
  let watchers = Table.create (module Fd) 16 in
  let wakeup = Lev.Async.create (fun _ -> ()) in
  let t =
    { readers = Table.create (module Fd) 64
    ; writers = Table.create (module Fd) 64
    ; to_close = Table.create (module Fd) 16
    ; mutex = Mutex.create ()
    ; scheduler_queue
    ; watchers
    ; ready_fds = []
    ; timers = Table.create (module Task_id) 16
    ; ready_timers = []
    ; state = Init { loop; wakeup }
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
  let action =
    let t = (Types.Scheduler.t ()).async_io in
    Mutex.protect t.mutex (fun () ->
      match t.state with
      | Shutting_down _ | Destroyed ->
        Code_error.raise "cannot use async io after shutdown" []
      | Init _ | Running _ ->
        if Fd.is_closed fd
        then `Done
        else (
          match Table.find t.to_close fd with
          | Some ivar -> `Wait ivar
          | None ->
            if Table.mem t.watchers fd
            then (
              let ivar = Fiber.Ivar.create () in
              Table.add_exn t.to_close fd ivar;
              let to_cancel = maybe_cancel t.readers fd [] in
              let to_cancel = maybe_cancel t.writers fd to_cancel in
              wakeup_loop t;
              `Cancel (Some ivar, to_cancel))
            else (
              Fd.close fd;
              let to_cancel = maybe_cancel t.readers fd [] in
              let to_cancel = maybe_cancel t.writers fd to_cancel in
              `Cancel (None, to_cancel))))
  in
  match action with
  | `Done -> Fiber.return ()
  | `Wait ivar -> Fiber.Ivar.read ivar
  | `Cancel (ivar, to_cancel) ->
    let* () =
      Fiber.parallel_iter to_cancel ~f:(fun (Fiber.Fill (ivar, v)) ->
        Fiber.Ivar.fill ivar v)
    in
    (match ivar with
     | None -> Fiber.return ()
     | Some ivar -> Fiber.Ivar.read ivar)
;;

let dedup_fds fds =
  match fds with
  | [] | [ _ ] -> fds
  | _ :: _ :: _ ->
    let seen = Table.create (module Fd) (List.length fds) in
    List.filter fds ~f:(fun (_label, fd) ->
      if Table.mem seen fd
      then false
      else (
        Table.add_exn seen fd ();
        true))
;;

let enqueue_ready (type a) (entries : (a * Fd.t) list) what : a Task.t =
  with_
  @@ fun t ->
  List.iter entries ~f:(fun (_, fd) ->
    if Fd.is_closed fd
    then Code_error.raise "Async_io.ready_one called on closed fd" [ "fd", Fd.to_dyn fd ]);
  let entries = dedup_fds entries in
  let table =
    match what with
    | `Read -> t.readers
    | `Write -> t.writers
  in
  let task =
    { ivar = Fiber.Ivar.create ()
    ; select = t
    ; what
    ; id = Task_id.gen ()
    ; fds = List.map entries ~f:snd
    ; status = Waiting
    }
  in
  List.iter entries ~f:(fun (value, fd) ->
    let q = Table.find_or_add table fd ~f:(fun _ -> Queue.create ()) in
    Queue.push q (Task (task, value)));
  wakeup_loop t;
  Task.User_task task
;;

let ready_one fds what =
  enqueue_ready (List.map fds ~f:(fun ((_, fd) as entry) -> entry, fd)) what
;;

let ready fd what = enqueue_ready [ (), fd ] what

let await_connect fd =
  let task = ready fd `Write in
  Task.await task
  >>| function
  | Error `Cancelled as e -> e
  | Ok () ->
    (match Unix.getsockopt_error (Fd.unsafe_to_unix_file_descr fd) with
     | exception exn -> Error (`Exn exn)
     | None -> Ok ()
     | Some err -> Error (`Exn (Unix.Unix_error (err, "connect", ""))))
;;

let connect f fd socket =
  let rec loop () =
    match f fd socket with
    | () -> Fiber.return (Ok ())
    | exception Unix.Unix_error (Unix.EISCONN, _, _) when Sys.win32 ->
      Fiber.return (Ok ())
    | exception Unix.Unix_error (EWOULDBLOCK, _, _) when Sys.win32 -> await_connect fd
    | exception Unix.Unix_error ((EINPROGRESS | EINTR), _, _) -> await_connect fd
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
      let task = ready fd `Write in
      Task.await task
      >>= (function
       | Ok () -> loop ()
       | Error `Cancelled as e -> Fiber.return e)
    | exception (Unix.Unix_error _ as exn) -> Fiber.return (Error (`Exn exn))
  in
  let* () = Fiber.return () in
  loop ()
;;
