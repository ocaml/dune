open Import

type state =
  { messages : User_message.t Queue.t
  ; mutable finish_requested : bool
  ; mutable finished : bool
  ; mutable status_line : User_message.Style.t Pp.t option
  ; mutable dirty : bool
  }

let make ~frames_per_second ~sleep (module Base : Console.Backend) : Console.Backend.t =
  let module T = struct
    let mutex = Mutex.create ()
    let finish_cv = Condition.create ()

    let state =
      { messages = Queue.create ()
      ; status_line = None
      ; finished = false
      ; finish_requested = false
      ; dirty = true
      }
    ;;

    let terminal_signal_mask = ref None

    let finish () =
      Mutex.protect mutex (fun () ->
        state.dirty <- true;
        state.finish_requested <- true;
        while not state.finished do
          Condition.wait finish_cv mutex
        done;
        Option.iter !terminal_signal_mask ~f:Terminal_signals.restore;
        terminal_signal_mask := None)
    ;;

    let print_user_message m =
      Mutex.protect mutex (fun () ->
        state.dirty <- true;
        Queue.push state.messages m)
    ;;

    let set_status_line sl =
      Mutex.protect mutex (fun () ->
        state.dirty <- true;
        state.status_line <- sl)
    ;;

    let print_if_no_status_line _msg = ()

    let reset () =
      Mutex.protect mutex (fun () ->
        state.dirty <- true;
        Queue.clear state.messages;
        state.status_line <- None;
        Base.reset ())
    ;;

    let reset_flush_history () =
      Mutex.protect mutex (fun () ->
        state.dirty <- true;
        Queue.clear state.messages;
        state.status_line <- None;
        Base.reset_flush_history ())
    ;;

    let render () =
      while not (Queue.is_empty state.messages) do
        Base.print_user_message (Queue.pop_exn state.messages)
      done;
      Base.set_status_line state.status_line
    ;;

    let cleanup exn =
      Mutex.protect mutex (fun () ->
        state.finished <- true;
        Option.iter exn ~f:(fun exn ->
          Log.warn "Console failed" [ "error", Exn_with_backtrace.to_dyn exn ]);
        (match Exn_with_backtrace.try_with Base.finish with
         | Ok () -> ()
         | Error exn ->
           (* we can't log to console because we are cleaning it up and we
              borked it *)
           Log.log (fun () ->
             Log.Message.create
               `Warn
               "threaded console error"
               [ "error", Exn_with_backtrace.to_dyn exn
               ; "message", Dyn.string "Error cleaning up console"
               ]));
        Condition.broadcast finish_cv)
    ;;

    let start () =
      Base.start ();
      terminal_signal_mask := Some (Terminal_signals.block ());
      let (_ : Thread.t) =
        Scheduler.spawn_thread ~name:"console"
        @@ fun () ->
        Terminal_signals.unblock ();
        let frame_rate = Time.Span.of_secs (1. /. float_of_int frames_per_second) in
        let rec loop last =
          let stop =
            Mutex.protect mutex (fun () ->
              if state.dirty
              then (
                render ();
                state.dirty <- false;
                state.finish_requested)
              else false)
          in
          if not stop
          then (
            let now = Time.now () in
            let elapsed = Time.diff now last in
            let time_budget =
              if elapsed >= frame_rate
              then Time.Span.zero
              else Time.Span.diff frame_rate elapsed
            in
            sleep time_budget;
            loop (Time.now ()))
        in
        match loop (Time.now ()) with
        | () -> cleanup None
        | exception exn ->
          let exn = Exn_with_backtrace.capture exn in
          cleanup (Some exn)
      in
      ()
    ;;
  end
  in
  (module T)
;;

module For_tests = struct
  let make = make
end

let progress ~frames_per_second =
  let module Progress = struct
    include (val Console.Backend.progress_no_flush)

    let set_status_line sl =
      set_status_line sl;
      flush stderr
    ;;
  end
  in
  make
    ~frames_per_second
    ~sleep:(fun d -> Unix.sleepf (Time.Span.to_secs d))
    (module Progress)
;;
