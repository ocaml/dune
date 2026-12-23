open Stdune

let kill_process_group pid signal ~is_process_group_leader =
  match (not Sys.win32) && is_process_group_leader with
  | true ->
    (* Send to the entire process group so that any child processes created by
       the job are also terminated.

       Here we could consider sending a signal to the job process directly in
       addition to sending it to the process group. This is what GNU [timeout]
       does, for example.

       The upside would be that we deliver the signal to that process even if it
       changes its process group. This upside is small because moving between
       the process groups is a very unusual thing to do (creation of a new
       process group is not a problem for us, unlike for [timeout]).

       The downside is that it's more complicated, but also that by sending the
       signal twice we're greatly increasing the existing race condition where
       we call [wait] in parallel with [kill]. *)
    ignore (Pid.kill pid `Group signal : [ `Delivered | `Dead ])
  | false ->
    (* Process groups are not supported on Windows (or even if they are, [spawn]
       does not know how to use them), so we're only sending the signal to the
       job itself.

      There can also be other situations where [Spawn] explicitly does not have
      a process group id that we know about. This happens when
      [is_process_group_leader] is [false]. In those cases, it doesn't make
      sense to pretend the pid corresponds to the correct process group. *)
    ignore (Pid.kill pid `Pid signal : [ `Delivered | `Dead ])
;;

type win32 =
  { mutex : Mutex.t
  ; something_is_running : Condition.t
  }

(* This mutable table is safe: it does not interact with the state we track in
   the build system. *)
type t =
  { win32 : win32 option
  ; table : (Pid.t, Event.job) Table.t
  ; events : Event.Queue.t
  ; mutable running_count : int
  }

let to_dyn { table; running_count; _ } =
  Dyn.record
    [ "table", Table.to_dyn Event.dyn_of_job table
    ; "running_count", Dyn.int running_count
    ]
;;

let with_lock t f =
  match t.win32 with
  | None -> f ()
  | Some { mutex; _ } -> Mutex.protect mutex f
;;

let is_running t pid = with_lock t (fun () -> Table.mem t.table pid)

let register_job t (job : Event.job) =
  with_lock t (fun () ->
    match Table.find t.table job.pid with
    | None ->
      Table.set t.table job.pid job;
      t.running_count <- t.running_count + 1;
      (match t.win32 with
       | None -> ()
       | Some { something_is_running; _ } ->
         if t.running_count = 1 then Condition.signal something_is_running)
    | Some _ ->
      Code_error.raise
        "process watcher registered a running job twice"
        [ "pid", Dyn.int (Pid.to_int job.pid) ])
;;

let remove t (proc_info : Proc.Process_info.t) =
  match Table.find t.table proc_info.pid with
  | None -> None
  | Some job ->
    t.running_count <- t.running_count - 1;
    Table.remove t.table proc_info.pid;
    Some job
;;

let running_count t = with_lock t (fun () -> t.running_count)

let running_pids t =
  with_lock t (fun () ->
    Table.foldi t.table ~init:Pid.Set.empty ~f:(fun pid _ acc -> Pid.Set.add acc pid))
;;

let killall t signal =
  with_lock t (fun () ->
    Table.iter t.table ~f:(fun (job : Event.job) ->
      kill_process_group
        job.pid
        signal
        ~is_process_group_leader:job.is_process_group_leader))
;;

exception Finished of Proc.Process_info.t

let wait_nonblocking_win32 t =
  try
    Table.iter t.table ~f:(fun (job : Event.job) ->
      match Proc.wait (Pid job.pid) [ WNOHANG ] with
      | None -> ()
      | Some proc_info -> raise_notrace (Finished proc_info));
    false
  with
  | Finished proc_info ->
    remove t proc_info
    |> Option.iter ~f:(fun job -> Event.Queue.send_job_completed t.events job proc_info);
    true
;;

let rec wait_unix t acc =
  match Proc.wait Any [ WNOHANG ] with
  | None -> acc
  | Some proc_info ->
    (match remove t proc_info with
     | None ->
       Dune_trace.emit Process (fun () -> Dune_trace.Event.unknown_process proc_info);
       wait_unix t acc
     | Some job ->
       let acc = Fiber.Fill (job.ivar, proc_info) :: acc in
       wait_unix t acc)
;;

let wait_unix t = List.rev (wait_unix t [])

let run_win32 t { mutex; something_is_running } =
  Mutex.lock mutex;
  while true do
    while t.running_count = 0 do
      Condition.wait something_is_running mutex
    done;
    while not (wait_nonblocking_win32 t) do
      Mutex.unlock mutex;
      Thread.delay 0.001;
      Mutex.lock mutex
    done
  done
;;

let init events =
  let win32 =
    if Sys.win32
    then Some { mutex = Mutex.create (); something_is_running = Condition.create () }
    else None
  in
  let t = { win32; table = Table.create (module Pid) 128; events; running_count = 0 } in
  Option.iter win32 ~f:(fun win32 ->
    let (_ : Thread.t) =
      Thread0.spawn ~name:"process-watcher" (fun () -> run_win32 t win32)
    in
    ());
  t
;;
