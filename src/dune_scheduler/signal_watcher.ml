open Stdune

let signos = List.map Thread0.interrupt_signals ~f:Signal.to_int

let macos_sigchld_warning =
  {|

*************************************************************************
* Failed to handle signal, press Control+C to perform an emergency exit *
*************************************************************************

|}
;;

let warning =
  {|

**************************************************************
* Press Control+C again quickly to perform an emergency exit *
**************************************************************

|}
;;

external sys_exit : int -> _ = "caml_sys_exit"

let windows_pipe =
  let mutex = Mutex.create () in
  let pipe = lazy (Unix.pipe ~cloexec:true ()) in
  fun () -> Mutex.protect mutex (fun () -> Lazy.force pipe)
;;

let ensure_windows_pipe () =
  if Sys.win32 then ignore (windows_pipe () : Unix.file_descr * Unix.file_descr)
;;

let signal_waiter () =
  if Sys.win32
  then (
    let r, w = windows_pipe () in
    let buf = Bytes.create 1 in
    Sys.set_signal Sys.sigint (Signal_handle (fun _ -> assert (Unix.write w buf 0 1 = 1)));
    Staged.stage (fun () ->
      assert (Unix.read r buf 0 1 = 1);
      Signal.Int))
  else Staged.stage (fun () -> Thread.wait_signal signos |> Signal.of_int)
;;

let run ~print_ctrl_c_warning q : unit =
  let last_exit_signals = Queue.create () in
  let one_second = Time.Span.of_secs 1. in
  let wait_signal = Staged.unstage (signal_waiter ()) in
  while true do
    let signal = wait_signal () in
    Dune_trace.emit Process (fun () -> Dune_trace.Event.signal_received signal);
    match signal with
    | _ when Signal.equal signal Thread0.signal_watcher_interrupt -> raise_notrace Exit
    | _ when Signal.equal signal Thread0.signal_watcher_debug ->
      Dune_trace.emit Diagnostics (fun () ->
        let dump = Debug.dump () in
        Dune_trace.Event.debug dump)
    | Chld -> Event.Queue.send_job_completed_ready q
    | Hup | Int | Quit | Term ->
      Event.Queue.send_shutdown q (Signal signal);
      let now = Time.now () in
      Queue.push last_exit_signals now;
      (* Discard old signals *)
      while
        Queue.length last_exit_signals > 0
        && Poly.(Time.diff now (Queue.peek_exn last_exit_signals) > one_second)
      do
        ignore (Queue.pop_exn last_exit_signals : Time.t)
      done;
      let n = Queue.length last_exit_signals in
      if n = 2 && print_ctrl_c_warning then prerr_endline warning;
      if n = 3 then sys_exit 1
    | _ ->
      (* On macOS, [sigwait] can occasionally return with success, yet skip
         setting `&signo` when waiting on a set containing [SIGCHLD]. OCaml
         returns invalid uninitialized garbage in this case. Ignore it rather
         than crashing the scheduler. *)
      prerr_endline macos_sigchld_warning;
      Event.Queue.send_job_completed_ready q
  done
;;

(* Make sure that we never have more than one signal watcher running at a time *)
let m = Mutex.create ()

let init ~print_ctrl_c_warning q =
  Thread0.spawn ~name:"signal-watcher" (fun () ->
    let res =
      Mutex.protect m (fun () ->
        try
          run ~print_ctrl_c_warning q;
          None
        with
        | Exit -> None
        | exn -> Some exn)
    in
    Option.iter res ~f:raise)
;;
