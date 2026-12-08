open Import
open Lwt.Syntax

let run ~state ~quit ~on_quit =
  let term = Notty_lwt.Term.create ~nosig:false () in
  let term_ref = ref (Some term) in
  let events_ref = ref (Notty_lwt.Term.events term) in
  let suspended = ref false in
  let resumed = Lwt_condition.create () in
  let term_size = Lwd.var (Notty_lwt.Term.size term) in
  let doc = View.document ~state ~term_size:(Lwd.get term_size) ~on_quit in
  let renderer = Renderer.make () in
  let refresh_stream, push_refresh = Lwt_stream.create () in
  let dirty = ref false in
  let rendering = ref false in
  let schedule_refresh () =
    if (not !dirty) && not !rendering
    then (
      dirty := true;
      if not (Lwt_stream.is_closed refresh_stream) then push_refresh (Some ()))
  in
  let root = Lwd.observe ~on_invalidate:(fun _ -> schedule_refresh ()) doc in
  let quit_event = Lwt.map (fun () -> `Quit) (Lwt.no_cancel quit) in
  let release_term () =
    match !term_ref with
    | None -> Lwt.return_unit
    | Some t ->
      term_ref := None;
      Notty_lwt.Term.release t
  in
  let render_once () =
    dirty := false;
    match !term_ref with
    | None -> Lwt.return_unit
    | Some term ->
      let size = Lwd.peek term_size in
      let rec stabilize () =
        let tree = Lwd.quick_sample root in
        Renderer.update renderer size tree;
        let image = Renderer.image renderer in
        if Lwd.is_damaged root then stabilize () else image
      in
      let image =
        rendering := true;
        Fun.protect ~finally:(fun () -> rendering := false) stabilize
      in
      Notty_lwt.Term.image term image
  in
  let sigtstp_handler =
    Lwt_unix.on_signal Sys.sigtstp (fun _ ->
      if not !suspended
      then (
        suspended := true;
        Lwt.async (fun () ->
          let* () = release_term () in
          Unix.kill (Unix.getpid ()) Sys.sigstop;
          Lwt.return_unit)))
  in
  let sigcont_handler =
    Lwt_unix.on_signal Sys.sigcont (fun _ ->
      if !suspended
      then (
        let new_term = Notty_lwt.Term.create ~nosig:false () in
        term_ref := Some new_term;
        events_ref := Notty_lwt.Term.events new_term;
        suspended := false;
        Lwd.set term_size (Notty_lwt.Term.size new_term);
        Lwt_condition.broadcast resumed ();
        schedule_refresh ()))
  in
  let rec event_loop () =
    if !suspended
    then
      let* next =
        Lwt.pick [ quit_event; Lwt.map (fun () -> `Resumed) (Lwt_condition.wait resumed) ]
      in
      match next with
      | `Quit -> Lwt.return_unit
      | `Resumed -> event_loop ()
    else
      let* next =
        Lwt.pick
          [ quit_event; Lwt.map (fun ev -> `Event ev) (Lwt_stream.get !events_ref) ]
      in
      match next with
      | `Quit ->
        on_quit ();
        Lwt.return_unit
      | `Event None ->
        if !suspended
        then event_loop ()
        else (
          on_quit ();
          Lwt.return_unit)
      | `Event (Some (`Resize size)) ->
        Lwd.set term_size size;
        event_loop ()
      | `Event (Some (#Notty.Unescape.event as event)) ->
        let event = (event : Notty.Unescape.event :> Ui.event) in
        ignore (Renderer.dispatch_event renderer event : [ `Handled | `Unhandled ]);
        event_loop ()
  in
  let rec render_loop () =
    let* next =
      Lwt.pick [ quit_event; Lwt.map (fun x -> `Tick x) (Lwt_stream.get refresh_stream) ]
    in
    match next with
    | `Quit | `Tick None -> Lwt.return_unit
    | `Tick (Some ()) ->
      let* () = render_once () in
      render_loop ()
  in
  let rec clock_loop () =
    let* res = Lwt.pick [ quit_event; Lwt.map (fun () -> `Tick) (Lwt_unix.sleep 1.0) ] in
    match res with
    | `Quit -> Lwt.return_unit
    | `Tick ->
      if Monitor_state.current_job_count state > 0
      then Monitor_state.set_now state (Unix.gettimeofday ());
      clock_loop ()
  in
  let with_quit_on_error f =
    Lwt.catch f (fun exn ->
      on_quit ();
      Lwt.fail exn)
  in
  Lwt.finalize
    (fun () ->
       let* () = render_once () in
       Lwt.join
         [ with_quit_on_error event_loop
         ; with_quit_on_error render_loop
         ; with_quit_on_error clock_loop
         ])
    (fun () ->
       on_quit ();
       Lwt_unix.disable_signal_handler sigtstp_handler;
       Lwt_unix.disable_signal_handler sigcont_handler;
       push_refresh None;
       Lwd.quick_release root;
       release_term ())
;;
