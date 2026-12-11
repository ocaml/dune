open Import
open Lwt.Syntax

type active_term =
  { term : Notty_lwt.Term.t
  ; input_fd : Lwt_unix.file_descr
  ; events : [ Notty.Unescape.event | `Resize of int * int ] Lwt_stream.t
  }

type term_state =
  | Active of active_term
  | Suspending of active_term
  | Suspended
  | In_editor
  | Closed

let create_active_term () =
  let raw_fd = Unix.dup Unix.stdin in
  let input_fd = Lwt_unix.of_unix_file_descr raw_fd in
  try
    let term = Notty_lwt.Term.create ~dispose:false ~nosig:false ~input:input_fd () in
    let events = Notty_lwt.Term.events term in
    { term; input_fd; events }
  with
  | exn ->
    Unix.close raw_fd;
    raise exn
;;

let release_active { term; input_fd; events } =
  let* () = Notty_lwt.Term.release term in
  let rec drain () =
    let* next = Lwt_stream.get events in
    match next with
    | Some _ -> drain ()
    | None -> Lwt.return_unit
  in
  let* () = drain () in
  let* () = Lwt_stream.closed events in
  let* () = Lwt.pause () in
  Lwt_unix.close input_fd
;;

let run ~state ~workspace_root ~quit ~on_quit =
  let initial = create_active_term () in
  let term_state = ref (Active initial) in
  let term_mutex = Lwt_mutex.create () in
  let resumed = Lwt_condition.create () in
  let term_size = Lwd.var (Drawing.Size.of_pair (Notty_lwt.Term.size initial.term)) in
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
  let close_term () =
    Lwt_mutex.with_lock term_mutex (fun () ->
      match !term_state with
      | Active active | Suspending active ->
        term_state := Closed;
        release_active active
      | Suspended | In_editor | Closed ->
        term_state := Closed;
        Lwt.return_unit)
  in
  let render_once () =
    Lwt_mutex.with_lock term_mutex (fun () ->
      dirty := false;
      match !term_state with
      | Suspending _ | Suspended | In_editor | Closed -> Lwt.return_unit
      | Active { term; _ } ->
        if not (Lwt.is_sleeping quit)
        then Lwt.return_unit
        else (
          let size = Drawing.Size.to_pair (Lwd.peek term_size) in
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
          Notty_lwt.Term.image term image))
  in
  let sigtstp_handler =
    Lwt_unix.on_signal Sys.sigtstp (fun _ ->
      match !term_state with
      | Active active when Lwt.is_sleeping quit ->
        term_state := Suspending active;
        Lwt.async (fun () ->
          Lwt.catch
            (fun () ->
               let* () =
                 Lwt_mutex.with_lock term_mutex (fun () ->
                   match !term_state with
                   | Suspending active ->
                     term_state := Suspended;
                     release_active active
                   | Active _ | Suspended | In_editor | Closed -> Lwt.return_unit)
               in
               if Lwt.is_sleeping quit then Unix.kill (Unix.getpid ()) Sys.sigstop;
               Lwt.return_unit)
            (fun _ ->
               on_quit ();
               Lwt.return_unit))
      | Active _ | Suspending _ | Suspended | In_editor | Closed -> ())
  in
  let sigcont_handler =
    Lwt_unix.on_signal Sys.sigcont (fun _ ->
      match !term_state with
      | Suspending _ | Suspended ->
        Lwt.async (fun () ->
          Lwt.catch
            (fun () ->
               let* () = Lwt.pause () in
               Lwt_mutex.with_lock term_mutex (fun () ->
                 match !term_state with
                 | Suspended when Lwt.is_sleeping quit ->
                   let active = create_active_term () in
                   term_state := Active active;
                   Lwd.set
                     term_size
                     (Drawing.Size.of_pair (Notty_lwt.Term.size active.term));
                   Lwt_condition.broadcast resumed ();
                   schedule_refresh ();
                   Lwt.return_unit
                 | Active _ | Suspending _ | Suspended | In_editor | Closed ->
                   Lwt.return_unit))
            (fun _ ->
               on_quit ();
               Lwt.return_unit))
      | Active _ | In_editor | Closed -> ())
  in
  let rec event_loop () =
    match !term_state with
    | Closed -> Lwt.return_unit
    | Suspending _ | Suspended | In_editor ->
      let* next =
        Lwt.pick [ quit_event; Lwt.map (fun () -> `Resumed) (Lwt_condition.wait resumed) ]
      in
      (match next with
       | `Quit -> Lwt.return_unit
       | `Resumed -> event_loop ())
    | Active { events = stream; _ } ->
      let* next =
        Lwt.pick [ quit_event; Lwt.map (fun ev -> `Event ev) (Lwt_stream.get stream) ]
      in
      (match next with
       | `Quit ->
         on_quit ();
         Lwt.return_unit
       | `Event None ->
         (match !term_state with
          | Active current when current.events == stream ->
            on_quit ();
            Lwt.return_unit
          | Active _ | Suspending _ | Suspended | In_editor -> event_loop ()
          | Closed -> Lwt.return_unit)
       | `Event (Some (`Resize size)) ->
         Lwd.set term_size (Drawing.Size.of_pair size);
         event_loop ()
       | `Event (Some (#Notty.Unescape.event as event)) ->
         let event = (event : Notty.Unescape.event :> Ui.event) in
         ignore (Renderer.dispatch_event renderer event : [ `Handled | `Unhandled ]);
         event_loop ())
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
      if Monitor_state.current_job_count state > 0 || Monitor_state.is_in_progress state
      then Monitor_state.set_now state (Time.now ());
      clock_loop ()
  in
  let run_in_editor cmd =
    let* entered =
      Lwt_mutex.with_lock term_mutex (fun () ->
        match !term_state with
        | Active active when Lwt.is_sleeping quit ->
          term_state := In_editor;
          let+ () = release_active active in
          true
        | Active _ | Suspending _ | Suspended | In_editor | Closed -> Lwt.return false)
    in
    if not entered
    then Lwt.return_unit
    else
      Lwt.finalize
        (fun () ->
           let+ res = Editor.run cmd in
           match res with
           | Ok () -> ()
           | Error message ->
             Monitor_state.set_toast
               state
               (Some { Monitor_state.Toast.kind = Error; message }))
        (fun () ->
           Lwt_mutex.with_lock term_mutex (fun () ->
             match !term_state with
             | In_editor when Lwt.is_sleeping quit ->
               let active = create_active_term () in
               term_state := Active active;
               Lwd.set term_size (Drawing.Size.of_pair (Notty_lwt.Term.size active.term));
               Lwt_condition.broadcast resumed ();
               schedule_refresh ();
               Lwt.return_unit
             | Active _ | Suspending _ | Suspended | In_editor | Closed -> Lwt.return_unit))
  in
  let rec editor_loop () =
    let* next =
      Lwt.pick
        [ quit_event; Lwt.map (fun loc -> `Open loc) (Monitor_state.next_open_loc state) ]
    in
    match next with
    | `Quit | `Open None -> Lwt.return_unit
    | `Open (Some loc) ->
      let* () =
        match Editor.resolve_editor ~env:Sys.getenv_opt with
        | None ->
          Monitor_state.set_toast
            state
            (Some
               { Monitor_state.Toast.kind = Error
               ; message = "Set $VISUAL or $EDITOR to open files."
               });
          Lwt.return_unit
        | Some editor ->
          let active_root =
            Option.value
              (Monitor_state.current_workspace_root state)
              ~default:workspace_root
          in
          (match Editor.target_of_loc ~workspace_root:active_root loc with
           | None ->
             Monitor_state.set_toast
               state
               (Some
                  { Monitor_state.Toast.kind = Error
                  ; message = "Selected diagnostic has no file path."
                  });
             Lwt.return_unit
           | Some target ->
             (match Editor.build_command ~editor target with
              | None ->
                Monitor_state.set_toast
                  state
                  (Some
                     { Monitor_state.Toast.kind = Error
                     ; message = "Invalid $VISUAL/$EDITOR value."
                     });
                Lwt.return_unit
              | Some cmd -> run_in_editor cmd))
      in
      editor_loop ()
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
         ; with_quit_on_error editor_loop
         ])
    (fun () ->
       on_quit ();
       Lwt_unix.disable_signal_handler sigtstp_handler;
       Lwt_unix.disable_signal_handler sigcont_handler;
       push_refresh None;
       Lwd.quick_release root;
       close_term ())
;;
