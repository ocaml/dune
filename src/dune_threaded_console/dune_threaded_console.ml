open Import

type lifecycle =
  | Init
  | Running of Terminal_signals.mask
  | Finishing of Terminal_signals.mask
  | Stopped of Terminal_signals.mask
  | Finished

type state =
  { messages : User_message.t Queue.t
  ; mutable lifecycle : lifecycle
  ; mutable status_line : User_message.Style.t Pp.t option
  ; mutable dirty : bool
  }

let make ~frames_per_second ~sleep (module Base : Console.Backend) : Console.Backend.t =
  let module T = struct
    let mutex = Mutex.create ()
    let finish_cv = Condition.create ()

    let state =
      { messages = Queue.create (); status_line = None; lifecycle = Init; dirty = true }
    ;;

    let finish () =
      Mutex.protect mutex (fun () ->
        let rec finish_locked () =
          match state.lifecycle with
          | Finished -> ()
          | Init -> Code_error.raise "threaded console finished before start" []
          | Running mask ->
            state.dirty <- true;
            state.lifecycle <- Finishing mask;
            finish_locked ()
          | Finishing _ ->
            Condition.wait finish_cv mutex;
            finish_locked ()
          | Stopped mask ->
            state.lifecycle <- Finished;
            Terminal_signals.restore mask;
            Condition.broadcast finish_cv
        in
        finish_locked ())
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
        (match state.lifecycle with
         | Running mask | Finishing mask -> state.lifecycle <- Stopped mask
         | Init | Stopped _ | Finished ->
           Code_error.raise "threaded console cleanup in invalid state" []);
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
      Mutex.protect mutex (fun () ->
        match state.lifecycle with
        | Init ->
          Base.start ();
          state.lifecycle <- Running (Terminal_signals.block ())
        | Running _ | Finishing _ | Stopped _ | Finished ->
          Code_error.raise "threaded console already started" []);
      let (_ : Thread.t) =
        Scheduler.spawn_thread ~name:"console"
        @@ fun () ->
        Terminal_signals.unblock ();
        let frame_rate = Time.Span.of_secs (1. /. float_of_int frames_per_second) in
        let rec loop last =
          let stop =
            Mutex.protect mutex (fun () ->
              match state.lifecycle with
              | Running _ ->
                if state.dirty
                then (
                  render ();
                  state.dirty <- false);
                false
              | Finishing _ ->
                if state.dirty
                then (
                  render ();
                  state.dirty <- false);
                true
              | Init | Stopped _ | Finished ->
                Code_error.raise "threaded console loop in invalid state" [])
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
