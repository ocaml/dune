open Import
open Lwt.Syntax

type active_term =
  { term : Notty_lwt.Term.t
  ; input_fd : Lwt_unix.file_descr
  ; events : [ Notty.Unescape.event | `Resize of int * int ] Lwt_stream.t
  ; mutable painted_rows : string array
  }

type suspending =
  { active : active_term
  ; mutable resumed_during_suspend : bool
  }

type term_state =
  | Active of active_term
  | Suspending of suspending
  | Suspended
  | In_editor
  | Closed

let create_active_term () =
  let raw_fd = Unix.dup Unix.stdin in
  let input_fd = Lwt_unix.of_unix_file_descr raw_fd in
  try
    let term = Notty_lwt.Term.create ~dispose:false ~nosig:false ~input:input_fd () in
    let events = Notty_lwt.Term.events term in
    { term; input_fd; events; painted_rows = [||] }
  with
  | exn ->
    Unix.close raw_fd;
    raise exn
;;

let release_active { term; input_fd; events; painted_rows = _ } =
  Lwt.finalize
    (fun () ->
       let* () = Notty_lwt.Term.release term in
       let* () = Lwt_stream.iter ignore events in
       let* () = Lwt_stream.closed events in
       Lwt.pause ())
    (fun () -> Lwt_unix.close input_fd)
;;

let max_frames_per_second = 60.

(* [Notty_lwt.Term.image] erases and redraws every row of each frame, which
   flickers. Only write the rows that changed, and ask the terminal to display
   them all at once with synchronized output (DEC private mode 2026), which
   terminals that lack it ignore. *)
let paint active ~size:(width, height) image =
  let row_buffer = Buffer.create 256 in
  let rows =
    Array.init height ~f:(fun row ->
      Buffer.clear row_buffer;
      Notty.Render.to_buffer row_buffer Notty.Cap.ansi (0, row) (width, 1) image;
      Buffer.contents row_buffer)
  in
  let changes = Buffer.create 4096 in
  Array.iteri rows ~f:(fun i row ->
    if
      i >= Array.length active.painted_rows
      || not (String.equal row active.painted_rows.(i))
    then Printf.bprintf changes "\x1b[%d;1H%s" (i + 1) row);
  if Buffer.length changes = 0
  then Lwt.return_unit
  else (
    active.painted_rows <- rows;
    (* Notty buffers its terminal setup in a channel of its own. *)
    let* () = Lwt_io.flush_all () in
    let* () =
      Lwt_io.write Lwt_io.stdout ("\x1b[?2026h" ^ Buffer.contents changes ^ "\x1b[?2026l")
    in
    Lwt_io.flush Lwt_io.stdout)
;;

let run ~state ~quit ~on_quit =
  let initial =
    try create_active_term () with
    | exn ->
      on_quit ();
      raise exn
  in
  let term_state = ref (Active initial) in
  let term_mutex = Lwt_mutex.create () in
  let close_term () =
    Lwt_mutex.with_lock term_mutex (fun () ->
      match !term_state with
      | Active active | Suspending { active; _ } ->
        term_state := Closed;
        release_active active
      | Suspended | In_editor | Closed ->
        term_state := Closed;
        Lwt.return_unit)
  in
  Lwt.finalize
    (fun () ->
       let resumed = Lwt_condition.create () in
       let term_size =
         Lwd.var (Drawing.Size.of_pair (Notty_lwt.Term.size initial.term))
       in
       let ui_effects, push_ui_effect = Lwt_stream.create () in
       let on_effect (eff : View.Effect.t) =
         match eff with
         | Quit -> on_quit ()
         | Open_loc loc ->
           if not (Lwt_stream.is_closed ui_effects) then push_ui_effect (Some (`Open loc))
         | Copy text ->
           if not (Lwt_stream.is_closed ui_effects)
           then push_ui_effect (Some (`Copy text))
       in
       let doc = View.document ~state ~term_size:(Lwd.get term_size) ~on_effect in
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
       let sync_renderer () =
         let size = Drawing.Size.to_pair (Lwd.peek term_size) in
         let rec stabilize () =
           let tree = Lwd.quick_sample root in
           Renderer.update renderer size tree;
           let image = Renderer.image renderer in
           if Lwd.is_damaged root then stabilize () else image
         in
         rendering := true;
         Fun.protect ~finally:(fun () -> rendering := false) stabilize
       in
       let render_once () =
         Lwt_mutex.with_lock term_mutex (fun () ->
           dirty := false;
           match !term_state with
           | Suspending _ | Suspended | In_editor | Closed -> Lwt.return_unit
           | Active active ->
             if not (Lwt.is_sleeping quit)
             then Lwt.return_unit
             else (
               let image = sync_renderer () in
               paint active ~size:(Drawing.Size.to_pair (Lwd.peek term_size)) image))
       in
       let restore_active () =
         let active = create_active_term () in
         term_state := Active active;
         Lwd.set term_size (Drawing.Size.of_pair (Notty_lwt.Term.size active.term));
         Lwt_condition.broadcast resumed ();
         schedule_refresh ()
       in
       let sigtstp_handler =
         Lwt_unix.on_signal Sys.sigtstp (fun _ ->
           match !term_state with
           | Active active when Lwt.is_sleeping quit ->
             let suspending = { active; resumed_during_suspend = false } in
             term_state := Suspending suspending;
             Lwt.async (fun () ->
               Lwt.catch
                 (fun () ->
                    Lwt_mutex.with_lock term_mutex (fun () ->
                      match !term_state with
                      | Suspending cur when Stdlib.( == ) cur suspending ->
                        let* () =
                          Lwt.catch
                            (fun () -> release_active cur.active)
                            (fun exn ->
                               term_state := Closed;
                               Lwt.fail exn)
                        in
                        term_state := Suspended;
                        if not (Lwt.is_sleeping quit)
                        then (
                          term_state := Closed;
                          Lwt.return_unit)
                        else if cur.resumed_during_suspend
                        then (
                          restore_active ();
                          Lwt.return_unit)
                        else (
                          Unix.kill (Unix.getpid ()) Sys.sigstop;
                          Lwt.return_unit)
                      | Active _ | Suspending _ | Suspended | In_editor | Closed ->
                        Lwt.return_unit))
                 (fun _ ->
                    on_quit ();
                    Lwt.return_unit))
           | Active _ | Suspending _ | Suspended | In_editor | Closed -> ())
       in
       let sigcont_handler =
         Lwt_unix.on_signal Sys.sigcont (fun _ ->
           match !term_state with
           | Suspending s -> s.resumed_during_suspend <- true
           | Suspended ->
             Lwt.async (fun () ->
               Lwt.catch
                 (fun () ->
                    let* () = Lwt.pause () in
                    Lwt_mutex.with_lock term_mutex (fun () ->
                      match !term_state with
                      | Suspended when Lwt.is_sleeping quit ->
                        restore_active ();
                        Lwt.return_unit
                      | Active _ | Suspending _ | Suspended | In_editor | Closed ->
                        Lwt.return_unit))
                 (fun _ ->
                    on_quit ();
                    Lwt.return_unit))
           | Active _ | In_editor | Closed -> ())
       in
       Lwt.finalize
         (fun () ->
            let rec event_loop () =
              match !term_state with
              | Closed -> Lwt.return_unit
              | Suspending _ | Suspended | In_editor ->
                let* next =
                  Lwt.pick
                    [ quit_event
                    ; Lwt.map (fun () -> `Resumed) (Lwt_condition.wait resumed)
                    ]
                in
                (match next with
                 | `Quit -> Lwt.return_unit
                 | `Resumed -> event_loop ())
              | Active ({ events = stream; _ } as active) ->
                let* next =
                  Lwt.pick
                    [ quit_event; Lwt.map (fun ev -> `Event ev) (Lwt_stream.get stream) ]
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
                   (* Resizing may have rearranged what is on the screen. *)
                   active.painted_rows <- [||];
                   Lwd.set term_size (Drawing.Size.of_pair size);
                   event_loop ()
                 | `Event (Some (#Notty.Unescape.event as event)) ->
                   if Lwd.is_damaged root then ignore (sync_renderer () : I.t);
                   let event = (event : Notty.Unescape.event :> Ui.event) in
                   ignore
                     (Renderer.dispatch_event renderer event : [ `Handled | `Unhandled ]);
                   event_loop ())
            in
            let rec render_loop () =
              let* next =
                Lwt.pick
                  [ quit_event
                  ; Lwt.map (fun x -> `Tick x) (Lwt_stream.get refresh_stream)
                  ]
              in
              match next with
              | `Quit | `Tick None -> Lwt.return_unit
              | `Tick (Some ()) ->
                let* () = render_once () in
                (* Updates made in the meantime are drawn together. *)
                let* () =
                  Lwt.pick
                    [ Lwt.map (fun `Quit -> ()) quit_event
                    ; Lwt_unix.sleep (1. /. max_frames_per_second)
                    ]
                in
                render_loop ()
            in
            let rec clock_loop () =
              let* res =
                Lwt.pick [ quit_event; Lwt.map (fun () -> `Tick) (Lwt_unix.sleep 1.0) ]
              in
              match res with
              | `Quit -> Lwt.return_unit
              | `Tick ->
                if
                  Monitor_state.current_job_count state > 0
                  || Monitor_state.is_in_progress state
                then Monitor_state.set_now state (Time.now ());
                clock_loop ()
            in
            let set_error_toast message = Monitor_state.set_toast state Error message in
            let run_in_editor cmd =
              let* entered =
                Lwt_mutex.with_lock term_mutex (fun () ->
                  match !term_state with
                  | Active active when Lwt.is_sleeping quit ->
                    term_state := In_editor;
                    let+ () = release_active active in
                    true
                  | Active _ | Suspending _ | Suspended | In_editor | Closed ->
                    Lwt.return false)
              in
              if not entered
              then Lwt.return_unit
              else
                Lwt.finalize
                  (fun () ->
                     let+ res = Editor.run cmd in
                     match res with
                     | Ok () -> ()
                     | Error message -> set_error_toast message)
                  (fun () ->
                     Lwt_mutex.with_lock term_mutex (fun () ->
                       match !term_state with
                       | In_editor when Lwt.is_sleeping quit ->
                         restore_active ();
                         Lwt.return_unit
                       | Active _ | Suspending _ | Suspended | In_editor | Closed ->
                         Lwt.return_unit))
            in
            let rec ui_effect_loop () =
              let* next =
                Lwt.pick
                  [ quit_event
                  ; Lwt.map (fun ev -> `Effect ev) (Lwt_stream.get ui_effects)
                  ]
              in
              match next with
              | `Quit | `Effect None -> Lwt.return_unit
              | `Effect (Some (`Open loc)) ->
                let workspace_root =
                  match Monitor_state.current_workspace_root state with
                  | Some root -> root
                  | None -> Path.External.cwd ()
                in
                let* () =
                  match
                    Editor.command_for_loc ~env:Sys.getenv_opt ~workspace_root loc
                  with
                  | Error message ->
                    set_error_toast message;
                    Lwt.return_unit
                  | Ok cmd -> run_in_editor cmd
                in
                ui_effect_loop ()
              | `Effect (Some (`Copy text)) ->
                let* () =
                  Lwt_mutex.with_lock term_mutex (fun () ->
                    match !term_state with
                    | Active _ when Lwt.is_sleeping quit ->
                      let tmux =
                        match Sys.getenv_opt "TMUX" with
                        | Some v -> not (String.is_empty (String.trim v))
                        | None -> false
                      in
                      Clipboard.write_osc52 Unix.stdout ~tmux text
                    | Active _ | Suspending _ | Suspended | In_editor | Closed ->
                      Lwt.return_unit)
                in
                ui_effect_loop ()
            in
            let with_quit_on_error f =
              Lwt.catch f (fun exn ->
                on_quit ();
                Lwt.fail exn)
            in
            let* () = render_once () in
            Lwt.join
              [ with_quit_on_error event_loop
              ; with_quit_on_error render_loop
              ; with_quit_on_error clock_loop
              ; with_quit_on_error ui_effect_loop
              ])
         (fun () ->
            Lwt_unix.disable_signal_handler sigtstp_handler;
            Lwt_unix.disable_signal_handler sigcont_handler;
            push_refresh None;
            push_ui_effect None;
            Lwd.quick_release root;
            Lwt.return_unit))
    (fun () ->
       on_quit ();
       close_term ())
;;
