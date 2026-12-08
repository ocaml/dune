open Stdune
module Monitor_state = Dune_monitor.Monitor_state
module View = Dune_monitor.View
module Trace_event = Dune_monitor.Trace_event
module Renderer = Nottui.Renderer
module I = Notty.I
module A = Notty.A

let render_lines (width, height) image =
  let image = I.zcat [ image; I.char A.empty ' ' width height ] in
  List.init height ~f:(fun row ->
    let buffer = Buffer.create width in
    Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
    String.trim (Buffer.contents buffer))
  |> List.filter ~f:(fun s -> not (String.is_empty s))
;;

let make_diag id msg : Dune_rpc.Private.Diagnostic.t =
  { targets = []
  ; id = Dune_rpc.Private.Diagnostic.Id.create id
  ; message = Pp.verbatim msg
  ; loc = None
  ; severity = Some Error
  ; promotion = []
  ; directory = None
  ; related = []
  }
;;

let with_view ~size f =
  let state = Monitor_state.create () in
  let term_size = Lwd.var size in
  let quit_called = ref false in
  let doc =
    View.document ~state ~term_size:(Lwd.get term_size) ~on_quit:(fun () ->
      quit_called := true)
  in
  let root = Lwd.observe doc in
  let renderer = Renderer.make () in
  let sample () =
    let rec stabilize () =
      let tree = Lwd.quick_sample root in
      Renderer.update renderer (Lwd.peek term_size) tree;
      let img = Renderer.image renderer in
      if Lwd.is_damaged root then stabilize () else img
    in
    render_lines (Lwd.peek term_size) (stabilize ())
  in
  Fun.protect
    ~finally:(fun () -> Lwd.quick_release root)
    (fun () -> f ~state ~renderer ~sample ~quit_called)
;;

let%expect_test "view renders status bar, tabs, diagnostics, jobs, trace, and quit" =
  with_view ~size:(80, 12) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    Monitor_state.set_progress
      state
      (In_progress
         { complete = 3
         ; remaining = 1
         ; failed = 1
         ; running_jobs = 1
         ; goals = 1
         ; run = Some 1
         ; started_at = None
         ; action_duration = 0.0
         });
    Monitor_state.set_now state 105.5;
    Monitor_state.apply_jobs
      state
      [ Start
          { id = Dune_rpc.Private.Job.Id.create 1
          ; pid = 4242
          ; description = Pp.verbatim "ocamlopt\n\x1b[31m-c foo.ml"
          ; started_at = 100.0
          }
      ];
    ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "Unbound value x") ]);
    Monitor_state.set_trace_path state (Some "_build/trace.csexp");
    let trace_ev =
      Trace_event.of_sexp
        (Csexp.List
           [ Atom "cache"; Atom "hit"; Atom "100"; List [ Atom "head"; Atom "foo.cmi" ] ])
      |> Option.value_exn
    in
    Monitor_state.add_trace_events state [ trace_ev ];
    printfn "=== Diagnostics tab ===";
    List.iter (sample ()) ~f:(printfn "%s");
    ignore (Renderer.dispatch_key renderer (`Tab, []));
    printfn "=== Jobs tab (via Tab) ===";
    List.iter (sample ()) ~f:(printfn "%s");
    ignore (Renderer.dispatch_key renderer (`Tab, []));
    printfn "=== Trace tab (via Tab) ===";
    List.iter (sample ()) ~f:(printfn "%s");
    ignore (Renderer.dispatch_key renderer (`Tab, []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'q', []));
    printfn "quit called: %b" !quit_called);
  [%expect
    {|
    === Diagnostics tab ===
    [?]――――――――――――― Done: 75% (3/4, 1 left) (failed: 1) (jobs: 1) ―――――――――――――――――
    [1] Diagnostics (1)   [2] Jobs (1)   [3] Trace (1)
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    [-][1/1]――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    Unbound value x
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    === Jobs tab (via Tab) ===
    [?]――――――――――――― Done: 75% (3/4, 1 left) (failed: 1) (jobs: 1) ―――――――――――――――――
    [1] Diagnostics (1)   [2] Jobs (1)   [3] Trace (1)
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    PID      ELAPSED   COMMAND
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    4242     5.5s      ocamlopt  [31m-c foo.ml
    === Trace tab (via Tab) ===
    [?]――――――――――――― Done: 75% (3/4, 1 left) (failed: 1) (jobs: 1) ―――――――――――――――――
    [1] Diagnostics (1)   [2] Jobs (1)   [3] Trace (1)
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    Trace: _build/trace.csexp | Events: 1 | Cache: 1 hits / 0 misses
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    cache/hit hit foo.cmi
    quit called: true
    |}]
;;

let contains_sub s ~sub =
  let slen = String.length s in
  let sublen = String.length sub in
  let rec loop i =
    if i + sublen > slen
    then false
    else if String.equal (String.sub s ~pos:i ~len:sublen) sub
    then true
    else loop (i + 1)
  in
  loop 0
;;

let%expect_test "help overlay intercepts keys without leaking to background pane" =
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "First error") ]);
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII '?', []));
    let help_lines = sample () in
    printfn
      "help visible: %b"
      (List.exists help_lines ~f:(fun s -> contains_sub s ~sub:"Press 'q'"));
    (* Pressing 'm' while help is open must dismiss help, NOT collapse diagnostics *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'm', []));
    let after_m = sample () in
    printfn
      "help dismissed: %b"
      (not (List.exists after_m ~f:(fun s -> contains_sub s ~sub:"Press 'q'")));
    printfn
      "diagnostic still expanded: %b"
      (List.exists after_m ~f:(fun s -> contains_sub s ~sub:"First error"));
    printfn "quit called: %b" !quit_called);
  [%expect
    {|
    help visible: true
    help dismissed: true
    diagnostic still expanded: true
    quit called: false |}]
;;

let%expect_test "diagnostic collapse state follows diagnostic id across add and remove" =
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let d1 = make_diag 1 "Error one" in
    let d2 = make_diag 2 "Error two" in
    let d3 = make_diag 3 "Error three" in
    ignore (Monitor_state.apply_diagnostics state [ Add d2; Add d3 ]);
    ignore (sample ());
    (* Click [-] on d2 at row 3, col 1 (row 0 = status, 1 = tabs, 2 = rule, 3 = d2 header) *)
    ignore (Renderer.dispatch_mouse renderer (`Press `Left, (1, 3), []));
    let lines1 = sample () in
    printfn
      "before add d1: d2 collapsed=%b d3 visible=%b"
      (not (List.exists lines1 ~f:(fun s -> String.equal s "Error two")))
      (List.exists lines1 ~f:(fun s -> String.equal s "Error three"));
    (* Add d1 (id 1 < id 2), shifting d2 from index 0 to index 1 *)
    ignore (Monitor_state.apply_diagnostics state [ Add d1 ]);
    let lines2 = sample () in
    printfn
      "after add d1: d1 visible=%b d2 collapsed=%b d3 visible=%b"
      (List.exists lines2 ~f:(fun s -> String.equal s "Error one"))
      (not (List.exists lines2 ~f:(fun s -> String.equal s "Error two")))
      (List.exists lines2 ~f:(fun s -> String.equal s "Error three"));
    (* Remove d1, shifting d2 back to index 0 *)
    ignore (Monitor_state.apply_diagnostics state [ Remove d1 ]);
    let lines3 = sample () in
    printfn
      "after remove d1: d2 collapsed=%b d3 visible=%b"
      (not (List.exists lines3 ~f:(fun s -> String.equal s "Error two")))
      (List.exists lines3 ~f:(fun s -> String.equal s "Error three")));
  [%expect
    {|
    before add d1: d2 collapsed=true d3 visible=true
    after add d1: d1 visible=true d2 collapsed=true d3 visible=true
    after remove d1: d2 collapsed=true d3 visible=true |}]
;;
