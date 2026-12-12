open Stdune
open Test_helpers
module Monitor_state = Dune_monitor.Monitor_state
module View = Dune_monitor.View
module Trace_event = Dune_monitor.Trace_event
module Renderer = Nottui.Renderer
module I = Notty.I
module A = Notty.A

let render_row_with cap ~width ~row image =
  let buffer = Buffer.create width in
  Notty.Render.to_buffer buffer cap (0, row) (width, 1) image;
  Buffer.contents buffer
;;

let render_row = render_row_with Notty.Cap.dumb

let render_rows (width, height) image =
  let image = I.zcat [ image; I.char A.empty ' ' width height ] in
  render_plain_rows ~size:(width, height) image
;;

let has_text lines sub =
  List.exists lines ~f:(fun s -> Base.String.is_substring s ~substring:sub)
;;

let with_view_at_size term_size f =
  let state = Monitor_state.create () in
  let quit_called = ref false in
  let doc =
    View.document ~state ~term_size:(Lwd.get term_size) ~on_quit:(fun () ->
      quit_called := true)
  in
  let root = Lwd.observe doc in
  let renderer = Renderer.make () in
  let sample () =
    let size = Dune_monitor.Drawing.Size.to_pair (Lwd.peek term_size) in
    render_rows size (stabilize_ui renderer size root)
  in
  Fun.protect
    ~finally:(fun () -> Lwd.quick_release root)
    (fun () -> f ~state ~renderer ~sample ~quit_called)
;;

let with_view ~size f =
  let term_size = Lwd.var (Dune_monitor.Drawing.Size.of_pair size) in
  with_view_at_size term_size (fun ~state ~renderer ~sample ~quit_called ->
    let lines () =
      List.map (sample ()) ~f:String.trim
      |> List.filter ~f:(fun s -> not (String.is_empty s))
    in
    f ~state ~renderer ~sample:lines ~quit_called)
;;

let type_utf_8 renderer text =
  let rec loop pos =
    if pos < String.length text
    then (
      let decoded = String.get_utf_8_uchar text pos in
      assert (Uchar.utf_decode_is_valid decoded);
      let uchar = Uchar.utf_decode_uchar decoded in
      let key =
        if Uchar.to_int uchar < 128 then `ASCII (Uchar.to_char uchar) else `Uchar uchar
      in
      ignore (Renderer.dispatch_key renderer (key, []));
      loop (pos + Uchar.utf_decode_length decoded))
  in
  loop 0
;;

let%expect_test "status updates stay on the first row, next to help" =
  let size width = Dune_monitor.Drawing.Size.of_pair (width, 12) in
  let term_size = Lwd.var (size 60) in
  with_view_at_size term_size (fun ~state ~renderer ~sample ~quit_called:_ ->
    let row n =
      render_row ~width:(Lwd.peek term_size).width ~row:n (Renderer.image renderer)
    in
    ignore (sample ());
    let tabs = row 1 in
    assert (String.starts_with tabs ~prefix:" [1] Diagnostics");
    let show () =
      ignore (sample ());
      assert (String.equal (row 1) (String.take tabs (Lwd.peek term_size).width));
      printfn "|%s|" (row 0)
    in
    List.iter [ 0; 3; 4 ] ~f:(fun attempt ->
      Monitor_state.set_connection state (Waiting { attempt });
      show ());
    Monitor_state.set_connection state Connected;
    let progress count =
      Monitor_state.set_progress
        state
        (In_progress
           { complete = count
           ; remaining = count
           ; failed = 0
           ; running_jobs = 1
           ; goals = 1
           ; run = None
           ; started_at = None
           ; action_duration = 0.0
           })
    in
    List.iter [ 9; 100_000; 9 ] ~f:(fun count ->
      progress count;
      show ());
    let click x = Renderer.dispatch_mouse renderer (`Press `Left, (x, 0), []) in
    List.iter [ 59; 5; 4; 3; 2; 1 ] ~f:(fun width ->
      Lwd.set term_size (size width);
      show ());
    assert (click 0 = `Handled);
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`Escape, []));
    Lwd.set term_size (size 60);
    ignore (sample ());
    printfn "gap handles click: %b" (click 3 = `Handled));
  [%expect
    {|
    |[?] Waiting for RPC server ―――――――――――――――――――――――――――――――――|
    |[?] Waiting for RPC server... ――――――――――――――――――――――――――――――|
    |[?] Waiting for RPC server ―――――――――――――――――――――――――――――――――|
    |[?] Done: 50% (9/18, 9 left) (jobs: 1) ―――――――――――――――――――――|
    |[?] Done: 50% (100000/200000, 100000 left) (jobs: 1) ―――――――|
    |[?] Done: 50% (9/18, 9 left) (jobs: 1) ―――――――――――――――――――――|
    |[?] Done: 50% (9/18, 9 left) (jobs: 1) ――――――――――――――――――――|
    |[?] D|
    |[?] |
    |[?]|
    |[?|
    |[|
    gap handles click: false
    |}]
;;

let%expect_test "failed status clips without wrapping above the tabs" =
  with_view ~size:(20, 12) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    ignore
      (Monitor_state.apply_diagnostics
         state
         [ Add (make_diag 1 "a"); Add (make_diag 2 "b") ]);
    Monitor_state.set_progress state Failed;
    ignore (sample ());
    let image = Renderer.image renderer in
    List.iter [ 0; 1 ] ~f:(fun row -> printfn "|%s|" (render_row ~width:20 ~row image)));
  [%expect
    {|
    |[?] Had 2 errors, wa|
    | [1] Diagnostics (2)|
    |}]
;;

let%expect_test "Shift-Tab cycles through the panes" =
  with_view ~size:(80, 12) (fun ~state ~renderer ~sample ~quit_called:_ ->
    let tab = Lwd.observe (Monitor_state.active_tab state) in
    Fun.protect
      ~finally:(fun () -> Lwd.quick_release tab)
      (fun () ->
         for _ = 1 to 4 do
           ignore (sample ());
           ignore (Renderer.dispatch_key renderer (`Tab, [ `Shift ]));
           print_endline (Monitor_state.Tab.label (Lwd.quick_sample tab))
         done));
  [%expect
    {|
    Builds
    Trace
    Jobs
    Diagnostics |}]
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
    Monitor_state.set_now state (Time.of_epoch_secs 105.5);
    Monitor_state.apply_jobs
      state
      [ Start { (make_job 1 4242 "ocamlopt\n\x1b[31m-c foo.ml") with started_at = 100.0 }
      ];
    ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "Unbound value x") ]);
    Monitor_state.set_trace_path
      state
      (Some (Path.External.of_string "/ws/_build/trace.csexp"));
    let trace_ev =
      parse_trace_event
        (list
           [ atom "cache"; atom "hit"; atom "100"; list [ atom "head"; atom "foo.cmi" ] ])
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
    [?] Done: 75% (3/4, 1 left) (failed: 1) (jobs: 1) [#1] ―――――――――――――――――――――――――
    [1] Diagnostics (1)   [2] Jobs (1)   [3] Trace (1)   [4] Builds (0)
    ████████████████████████████████████████████████████████████░░░░░░░░░░░░░░░░░░░░
    [-][1/1]―――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    Unbound value x
    ―――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    === Jobs tab (via Tab) ===
    [?] Done: 75% (3/4, 1 left) (failed: 1) (jobs: 1) [#1] ―――――――――――――――――――――――――
    [1] Diagnostics (1)   [2] Jobs (1)   [3] Trace (1)   [4] Builds (0)
    ████████████████████████████████████████████████████████████░░░░░░░░░░░░░░░░░░░░
    PID      ELAPSED   COMMAND
    ―――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    4242     5.5s      ocamlopt  [31m-c foo.ml
    === Trace tab (via Tab) ===
    [?] Done: 75% (3/4, 1 left) (failed: 1) (jobs: 1) [#1] ―――――――――――――――――――――――――
    [1] Diagnostics (1)   [2] Jobs (1)   [3] Trace (1)   [4] Builds (0)
    ████████████████████████████████████████████████████████████░░░░░░░░░░░░░░░░░░░░
    Trace: /ws/_build/trace.csexp | Events: 1 | Cache: 1 hits / 0 misses
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    cache/hit hit foo.cmi
    quit called: true
    |}]
;;

let%expect_test "help overlay intercepts keys without leaking to background pane" =
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "First error") ]);
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII '?', []));
    let help_lines = sample () in
    printfn "help visible: %b" (has_text help_lines "Press 'q'");
    (* Pressing 'm' while help is open must dismiss help, NOT collapse diagnostics *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'm', []));
    let after_m = sample () in
    printfn "help dismissed: %b" (not (has_text after_m "Press 'q'"));
    printfn "diagnostic still expanded: %b" (has_text after_m "First error");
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

let%expect_test "empty panes, tab hotkeys, synopsis truncation, and tiny sizes" =
  with_view ~size:(40, 10) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let show_nonempty label =
      let lines = sample () in
      printfn "%s: %s" label (String.concat ~sep:" | " lines)
    in
    show_nonempty "empty diag";
    ignore (Renderer.dispatch_key renderer (`ASCII '2', []));
    show_nonempty "empty jobs";
    ignore (Renderer.dispatch_key renderer (`ASCII '3', []));
    show_nonempty "empty trace";
    ignore (Renderer.dispatch_key renderer (`ASCII '1', []));
    ignore
      (Monitor_state.apply_diagnostics
         state
         [ Add (make_diag 1 "a-very-long-diagnostic-headline-that-should-truncate") ]);
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'm', []));
    let collapsed = sample () in
    printfn "collapsed has ellipsis: %b" (has_text collapsed "..."));
  List.iter
    [ 0, 0; 1, 1; 10, 5 ]
    ~f:(fun size ->
      with_view ~size (fun ~state ~renderer:_ ~sample ~quit_called:_ ->
        Monitor_state.set_connection state Connected;
        ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "tiny") ]);
        ignore (sample ())));
  printfn "tiny sizes rendered cleanly: true";
  [%expect
    {|
    empty diag: [?] Initializing... ―――――――――――――――――――― | [1] Diagnostics (0)   [2] Jobs (0)   [3 | ―――――――――――――――――――――――――――――――――――――――― | No diagnostics.
    empty jobs: [?] Initializing... ―――――――――――――――――――― | [1] Diagnostics (0)   [2] Jobs (0)   [3 | ―――――――――――――――――――――――――――――――――――――――― | No running jobs.
    empty trace: [?] Initializing... ―――――――――――――――――――― | [1] Diagnostics (0)   [2] Jobs (0)   [3 | ―――――――――――――――――――――――――――――――――――――――― | Trace: <none> | Events: 0 | Cache: n/a ( | ―――――――――――――――――――――――――――――――――――――――― | Waiting for trace events...
    collapsed has ellipsis: true
    tiny sizes rendered cleanly: true |}]
;;

let%expect_test "state-machine fuzz over Monitor_state, View, input, and resizes" =
  let rng = ref 0x1234567 in
  let next_int bound =
    rng := ((!rng * 1103515245) + 12345) land 0x3fffffff;
    !rng mod bound
  in
  let state = Monitor_state.create () in
  let term_size = Lwd.var { Dune_monitor.Drawing.Size.width = 80; height = 24 } in
  let quit_called = ref false in
  let doc =
    View.document ~state ~term_size:(Lwd.get term_size) ~on_quit:(fun () ->
      quit_called := true)
  in
  let root = Lwd.observe doc in
  let trace_root = Lwd.observe (Monitor_state.trace_events state) in
  let renderer = Renderer.make () in
  let max_iters = ref 0 in
  let max_retained = ref 0 in
  let stabilize () =
    let size = Dune_monitor.Drawing.Size.to_pair (Lwd.peek term_size) in
    let rec loop n =
      let tree = Lwd.quick_sample root in
      Renderer.update renderer size tree;
      ignore (Renderer.image renderer : I.t);
      if Lwd.is_damaged root
      then if n >= 10 then failwith "stabilize did not converge" else loop (n + 1)
      else n
    in
    let iters = loop 1 in
    if iters > !max_iters then max_iters := iters;
    let retained = List.length (Lwd.quick_sample trace_root) in
    if retained > !max_retained then max_retained := retained
  in
  let keys =
    [| `ASCII '1'
     ; `ASCII '2'
     ; `ASCII '3'
     ; `ASCII '4'
     ; `Tab
     ; `ASCII 'm'
     ; `ASCII 'j'
     ; `ASCII 'k'
     ; `ASCII 'h'
     ; `ASCII 'l'
     ; `ASCII '?'
     ; `Arrow `Down
     ; `Arrow `Up
     ; `Page `Down
     ; `Page `Up
     ; `Home
     ; `End
     ; `ASCII 'g'
     ; `ASCII 'G'
    |]
  in
  let sample_trace i =
    parse_trace_event
      (list
         [ atom "cache"
         ; atom (if i mod 2 = 0 then "hit" else "miss")
         ; atom (Int.to_string i)
         ; list [ atom "head"; atom (Printf.sprintf "f%d.cmi" i) ]
         ])
  in
  Fun.protect
    ~finally:(fun () ->
      Lwd.quick_release root;
      Lwd.quick_release trace_root)
    (fun () ->
       for step = 1 to 500 do
         (match next_int 11 with
          | 0 ->
            let id = 1 + next_int 6 in
            ignore
              (Monitor_state.apply_diagnostics
                 state
                 [ Add (make_diag id (Printf.sprintf "err %d\nline2" step)) ])
          | 1 ->
            let id = 1 + next_int 6 in
            ignore (Monitor_state.apply_diagnostics state [ Remove (make_diag id "") ])
          | 2 ->
            let id = 1 + next_int 5 in
            Monitor_state.apply_jobs
              state
              [ Start
                  { (make_job id (1000 + id) (Printf.sprintf "cmd %d" step)) with
                    started_at = float_of_int step
                  }
              ]
          | 3 ->
            let id = 1 + next_int 5 in
            Monitor_state.apply_jobs state [ Stop (Dune_rpc.Private.Job.Id.create id) ]
          | 4 ->
            Monitor_state.set_connection
              state
              (match next_int 3 with
               | 0 -> Waiting { attempt = step }
               | 1 -> Connected
               | _ -> Disconnected)
          | 5 ->
            Monitor_state.set_progress
              state
              (match next_int 5 with
               | 0 -> Waiting
               | 1 ->
                 In_progress
                   { complete = next_int 50
                   ; remaining = next_int 50
                   ; failed = next_int 5
                   ; running_jobs = next_int 8
                   ; goals = 1
                   ; run = Some step
                   ; started_at = None
                   ; action_duration = 0.0
                   }
               | 2 -> Interrupted
               | 3 -> Success
               | _ -> Failed)
          | 6 ->
            let count = 1 + next_int 15 in
            Monitor_state.add_trace_events
              state
              (List.init count ~f:(fun i -> sample_trace (step + i)))
          | 7 ->
            let k = keys.(next_int (Array.length keys)) in
            ignore (Renderer.dispatch_key renderer (k, []))
          | 8 ->
            let { Dune_monitor.Drawing.Size.width = w; height = h } =
              Lwd.peek term_size
            in
            let x = if w = 0 then 0 else next_int w in
            let y = if h = 0 then 0 else next_int h in
            ignore (Renderer.dispatch_mouse renderer (`Press `Left, (x, y), []));
            ignore (Renderer.dispatch_mouse renderer (`Release, (x, y), []))
          | 9 ->
            let width = next_int 120 in
            let height = next_int 40 in
            Lwd.set term_size { width; height }
          | _ ->
            if next_int 2 = 0
            then Monitor_state.clear_rpc_state state
            else Monitor_state.reset_trace state);
         Monitor_state.set_now state (Time.of_epoch_secs (float_of_int (step + 5)));
         stabilize ()
       done);
  printfn
    "converged<=5: %b bounded<=500: %b quit=%b"
    (!max_iters <= 5)
    (!max_retained <= 500)
    !quit_called;
  [%expect {| converged<=5: true bounded<=500: true quit=false |}]
;;

let%expect_test "removing a diagnostic prunes its collapse override" =
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let d1 = make_diag 1 "Old error" in
    ignore (Monitor_state.apply_diagnostics state [ Add d1 ]);
    ignore (sample ());
    ignore (Renderer.dispatch_mouse renderer (`Press `Left, (1, 3), []));
    let collapsed = sample () in
    printfn
      "collapsed old error: %b"
      (not (List.exists collapsed ~f:(fun s -> String.equal s "Old error")));
    ignore (Monitor_state.apply_diagnostics state [ Remove d1 ]);
    ignore (sample ());
    let d1_new = make_diag 1 "New error after reconnect" in
    ignore (Monitor_state.apply_diagnostics state [ Add d1_new ]);
    let reopened = sample () in
    printfn
      "new error visible: %b"
      (List.exists reopened ~f:(fun s -> String.equal s "New error after reconnect")));
  [%expect
    {|
    collapsed old error: true
    new error visible: true |}]
;;

let%expect_test "diagnostics show related messages, badges, warning filter, and cursor" =
  with_view ~size:(80, 18) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let pos = { Lexing.pos_fname = "foo.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 } in
    let loc : Lexbuf.Loc.t = { start = pos; stop = pos } in
    let err : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 1 "Type error") with
        promotion = [ { in_build = "_build/default/foo.ml"; in_source = "foo.ml" } ]
      ; related = [ { message = Pp.verbatim "Defined here"; loc } ]
      }
    in
    let warn : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 2 "Unused var") with severity = Some Warning }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add err; Add warn ]);
    printfn "=== initial ===";
    List.iter (sample ()) ~f:(printfn "%s");
    ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    let after_toggle = sample () in
    printfn
      "selected err collapsed: %b"
      (has_text after_toggle ">[+][1/2]" && not (has_text after_toggle "Defined here"));
    ignore (Renderer.dispatch_key renderer (`ASCII 'w', []));
    let after_w = sample () in
    printfn "warning hidden after w: %b" (not (has_text after_w "Unused var"));
    ignore (Renderer.dispatch_key renderer (`ASCII 'w', []));
    let after_w2 = sample () in
    printfn "warning restored after w: %b" (has_text after_w2 "Unused var"));
  [%expect
    {|
    === initial ===
    [?] Initializing... ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    [1] Diagnostics (1 err, 1 warn)   [2] Jobs (0)   [3] Trace (0)   [4] Builds (0)
    ――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    [-][1/2][PROMOTABLE]―――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    Type error
    File "foo.ml", line 1, characters 0-0:
    Defined here
    [-][2/2][WARN]―――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    Unused var
    ―――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――――
    selected err collapsed: true
    warning hidden after w: true
    warning restored after w: true |}]
;;

let%expect_test "action keys enqueue RPC commands and shutdown requires confirmation" =
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let err : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 1 "Diff") with
        promotion = [ { in_build = "_build/default/a.ml"; in_source = "a.ml" } ]
      }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add err ]);
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'p', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'P', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'f', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 't', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'r', []));
    (* First X asks for confirmation; pressing z cancels it *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'X', []));
    let prompt_lines = sample () in
    printfn "shutdown prompt visible: %b" (has_text prompt_lines "Press 'X' again");
    ignore (Renderer.dispatch_key renderer (`ASCII 'z', []));
    let cancel_lines = sample () in
    printfn "shutdown cancelled: %b" (has_text cancel_lines "Shutdown cancelled.");
    (* Double X enqueues Shutdown *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'X', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'X', []));
    ignore (Renderer.dispatch_key renderer (`Escape, []));
    let after_esc = sample () in
    printfn "toast cleared by Esc: %b" (not (has_text after_esc "Press 'X' again"));
    let show_action = function
      | Monitor_state.Action.Build_targets ts -> "build:" ^ String.concat ~sep:"+" ts
      | Promote_files fs -> "promote:" ^ String.concat ~sep:"," fs
      | Promote_all -> "promote_all"
      | Format -> "format"
      | Runtest -> "runtest"
      | Flush_file_watcher -> "flush"
      | Shutdown -> "shutdown"
      | Set_concurrency _ -> "set_concurrency"
    in
    Lwt_main.run
      (let open Lwt.Syntax in
       let rec drain n acc =
         if n = 0
         then Lwt.return (List.rev acc)
         else
           let* a = Monitor_state.next_action state in
           drain (n - 1) (Option.value_exn a :: acc)
       in
       let+ actions = drain 6 [] in
       printfn "actions: %s" (List.map actions ~f:show_action |> String.concat ~sep:", ")));
  [%expect
    {|
    shutdown prompt visible: true
    shutdown cancelled: true
    toast cleared by Esc: true
    actions: promote:a.ml, promote_all, format, runtest, flush, shutdown |}]
;;

let%expect_test "interactive substring filter works in Diagnostics and Trace" =
  with_view ~size:(80, 18) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    let d1 = make_diag 1 "Type mismatch in alpha" in
    let d2 = make_diag 2 "Unbound value qux" in
    ignore (Monitor_state.apply_diagnostics state [ Add d1; Add d2 ]);
    ignore (sample ());
    (* Enter filter mode and type 'q','u','x' — must not quit! *)
    let send_keys keys =
      List.iter keys ~f:(fun k -> ignore (Renderer.dispatch_key renderer k))
    in
    send_keys [ `ASCII '/', []; `ASCII 'q', []; `ASCII 'u', []; `ASCII 'x', [] ];
    let lines1 = sample () in
    printfn
      "diag filter 'qux': quit=%b has_d1=%b has_d2=%b has_bar=%b"
      !quit_called
      (has_text lines1 "Type mismatch")
      (has_text lines1 "Unbound value qux")
      (has_text lines1 "Filter: qux_");
    (* Confirm with Enter, then clear with Ctrl-U after re-opening and test case-insensitive *)
    send_keys [ `Enter, [] ];
    let lines_applied = sample () in
    printfn
      "diag applied bar: %b"
      (has_text lines_applied "Filter: qux  ('/' edit, Esc clear)");
    send_keys
      [ `ASCII '/', []
      ; `ASCII 'u', [ `Ctrl ]
      ; `ASCII 'M', []
      ; `ASCII 'I', []
      ; `ASCII 'S', []
      ; `ASCII 'x', []
      ; `Backspace, []
      ; `Enter, []
      ];
    let lines2 = sample () in
    printfn
      "diag filter 'MIS': has_d1=%b has_d2=%b"
      (has_text lines2 "Type mismatch")
      (has_text lines2 "Unbound value qux");
    (* Escape clears active filter *)
    send_keys [ `Escape, [] ];
    let lines3 = sample () in
    printfn
      "diag after Esc: has_d1=%b has_d2=%b has_bar=%b"
      (has_text lines3 "Type mismatch")
      (has_text lines3 "Unbound value qux")
      (has_text lines3 "Filter:");
    (* Switch to Trace tab and filter events *)
    let mk_ev name =
      parse_trace_event
        (list [ atom "cache"; atom "hit"; atom "10"; list [ atom "head"; atom name ] ])
    in
    Monitor_state.add_trace_events state [ mk_ev "foo.cmi"; mk_ev "bar.cmi" ];
    send_keys [ `ASCII '3', [] ];
    ignore (sample ());
    send_keys
      [ `ASCII '/', []; `ASCII 'B', []; `ASCII 'A', []; `ASCII 'R', []; `Enter, [] ];
    let tlines1 = sample () in
    printfn
      "trace filter 'BAR': has_foo=%b has_bar=%b"
      (has_text tlines1 "foo.cmi")
      (has_text tlines1 "bar.cmi");
    send_keys [ `Escape, [] ];
    let tlines2 = sample () in
    printfn
      "trace after Esc: has_foo=%b has_bar=%b"
      (has_text tlines2 "foo.cmi")
      (has_text tlines2 "bar.cmi"));
  [%expect
    {|
    diag filter 'qux': quit=false has_d1=false has_d2=true has_bar=true
    diag applied bar: true
    diag filter 'MIS': has_d1=true has_d2=false
    diag after Esc: has_d1=true has_d2=true has_bar=false
    trace filter 'BAR': has_foo=false has_bar=true
    trace after Esc: has_foo=true has_bar=true |}]
;;

let%expect_test "Unicode input in Diagnostics and Trace filters" =
  with_view ~size:(100, 18) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let unicode = "lib/café/東京😀.ml" in
    let ascii = "lib/caf/.ml" in
    ignore
      (Monitor_state.apply_diagnostics
         state
         [ Add (make_diag 1 unicode); Add (make_diag 2 ascii) ]);
    let event name =
      parse_trace_event
        (list [ atom "cache"; atom "hit"; atom "10"; list [ atom "head"; atom name ] ])
    in
    Monitor_state.add_trace_events state [ event unicode; event ascii ];
    List.iter [ '1'; '3' ] ~f:(fun tab ->
      let key key = ignore (Renderer.dispatch_key renderer key) in
      key (`ASCII tab, []);
      ignore (sample ());
      key (`ASCII '/', []);
      type_utf_8 renderer "café/東京😀";
      key (`Uchar (Uchar.of_int 0xe9), [ `Ctrl ]);
      let lines = sample () in
      printfn
        "%c editing: exact=%b unicode=%b ascii=%b"
        tab
        (has_text lines "Filter: café/東京😀_")
        (has_text lines unicode)
        (has_text lines ascii);
      key (`Enter, []);
      printfn
        "%c applied: exact=%b"
        tab
        (has_text (sample ()) "Filter: café/東京😀  ('/' edit, Esc clear)");
      key (`ASCII '/', []);
      key (`ASCII 'u', [ `Ctrl ]);
      type_utf_8 renderer "xé界😀";
      List.iter [ "xé界😀"; "xé界"; "xé"; "x"; ""; "" ] ~f:(fun query ->
        printfn
          "%c backspace: %S exact=%b"
          tab
          query
          (has_text (sample ()) ("Filter: " ^ query ^ "_"));
        key (`Backspace, []));
      key (`Escape, []);
      let lines = sample () in
      printfn
        "%c cleared: both=%b bar=%b"
        tab
        (has_text lines unicode && has_text lines ascii)
        (has_text lines "Filter:")));
  [%expect
    {|
    1 editing: exact=true unicode=true ascii=false
    1 applied: exact=true
    1 backspace: "x\195\169\231\149\140\240\159\152\128" exact=true
    1 backspace: "x\195\169\231\149\140" exact=true
    1 backspace: "x\195\169" exact=true
    1 backspace: "x" exact=true
    1 backspace: "" exact=true
    1 backspace: "" exact=true
    1 cleared: both=true bar=false
    3 editing: exact=true unicode=true ascii=false
    3 applied: exact=true
    3 backspace: "x\195\169\231\149\140\240\159\152\128" exact=true
    3 backspace: "x\195\169\231\149\140" exact=true
    3 backspace: "x\195\169" exact=true
    3 backspace: "x" exact=true
    3 backspace: "" exact=true
    3 backspace: "" exact=true
    3 cleared: both=true bar=false
    |}]
;;

let%expect_test
    "trace tab shows n/a cache, file_watcher warning, pause, and category filter"
  =
  with_view ~size:(100, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    Monitor_state.set_active_tab state Trace;
    let ev_build =
      parse_trace_event
        (list
           [ atom "build"
           ; atom "build-start"
           ; atom "100"
           ; list [ atom "run_id"; atom "1" ]
           ])
    in
    let ev_proc =
      parse_trace_event
        (list
           [ atom "process"
           ; atom "start"
           ; atom "200"
           ; list [ atom "prog"; atom "ocamlc" ]
           ])
    in
    let ev_warn =
      parse_trace_event (list [ atom "file_watcher"; atom "queue_overflow"; atom "300" ])
    in
    Monitor_state.add_trace_events state [ ev_build; ev_proc ];
    let lines = sample () in
    printfn "cache n/a shown: %b" (has_text lines "Cache: n/a (DUNE_TRACE=+cache)");
    ignore (Renderer.dispatch_key renderer (`ASCII ' ', []));
    Monitor_state.add_trace_events state [ ev_warn ];
    let paused_lines = sample () in
    printfn "paused header +1: %b" (has_text paused_lines "[PAUSED +1]");
    printfn "warning banner shown: %b" (has_text paused_lines "File watcher warning");
    printfn
      "new event hidden while paused: %b"
      (not (has_text paused_lines "WARNING: queue_overflow"));
    ignore (Renderer.dispatch_key renderer (`ASCII ' ', []));
    let resumed_lines = sample () in
    printfn
      "new event visible after unpause: %b"
      (has_text resumed_lines "WARNING: queue_overflow");
    ignore (Renderer.dispatch_key renderer (`ASCII 'c', []));
    let filtered = sample () in
    printfn "filter build header: %b" (has_text filtered "Filter: build");
    printfn "build event kept: %b" (has_text filtered "build/build-start");
    printfn "process event filtered out: %b" (not (has_text filtered "process/start")));
  [%expect
    {|
    cache n/a shown: true
    paused header +1: true
    warning banner shown: true
    new event hidden while paused: true
    new event visible after unpause: true
    filter build header: true
    build event kept: true
    process event filtered out: true |}]
;;

let%expect_test "pressing d toggles inline promotion diff preview on selected diagnostic" =
  let dir = Temp.create Dir ~prefix:"dune-monitor-diff" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let src = Filename.concat (Path.to_absolute_filename dir) "expected.ml" in
       let dst = Filename.concat (Path.to_absolute_filename dir) "actual.ml" in
       Result.ok_exn (Io.String_path.write_file src "let x = 1\nlet y = 2\nlet z = 3\n");
       Result.ok_exn (Io.String_path.write_file dst "let x = 1\nlet y = 42\nlet z = 3\n");
       with_view ~size:(96, 18) (fun ~state ~renderer ~sample ~quit_called:_ ->
         Monitor_state.set_connection state Connected;
         let err : Dune_rpc.Private.Diagnostic.t =
           { (make_diag 1 "Expect test diff") with
             promotion = [ { in_build = dst; in_source = src } ]
           }
         in
         ignore (Monitor_state.apply_diagnostics state [ Add err ]);
         ignore (sample ());
         ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
         ignore (Renderer.dispatch_key renderer (`ASCII 'd', []));
         let with_diff = sample () in
         printfn "diff shows removed: %b" (has_text with_diff "-let y = 2");
         printfn "diff shows added: %b" (has_text with_diff "+let y = 42");
         printfn "diff shows hunk: %b" (has_text with_diff "@@ ");
         ignore (Renderer.dispatch_key renderer (`ASCII 'd', []));
         let closed = sample () in
         printfn "second d hides diff: %b" (not (has_text closed "+let y = 42"))));
  [%expect
    {|
    diff shows removed: true
    diff shows added: true
    diff shows hunk: true
    second d hides diff: true |}]
;;

let%expect_test "builds tab displays rounds and expands performance breakdown" =
  with_view ~size:(96, 16) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let events =
      [ parse_trace_event
          (list
             [ atom "file_watcher"
             ; atom "changed"
             ; atom "100"
             ; list [ atom "path"; atom "src/foo.ml" ]
             ])
      ; parse_trace_event
          (list
             [ atom "build"
             ; atom "build-start"
             ; atom "200"
             ; list [ atom "run_id"; atom "7" ]
             ; list [ atom "restart"; atom "false" ]
             ])
      ; parse_trace_event
          (list
             [ atom "build"
             ; atom "build-restart"
             ; atom "300"
             ; list [ atom "run_id"; atom "7" ]
             ; list [ atom "reasons"; list [ atom "src/bar.ml" ] ]
             ])
      ; parse_trace_event
          (list
             [ atom "build"
             ; atom "build-finish"
             ; list [ atom "200"; atom "2000000000" ]
             ; list [ atom "run_id"; atom "7" ]
             ; list [ atom "outcome"; atom "success" ]
             ; list [ atom "restart_duration"; atom "250000000" ]
             ; list
                 [ atom "process_times"
                 ; list
                     [ list [ atom "count"; atom "12" ]
                     ; list [ atom "elapsed_time"; atom "6000000000" ]
                     ]
                 ]
             ; list
                 [ atom "rules"
                 ; list
                     [ list [ atom "discovered"; atom "40" ]
                     ; list [ atom "validated"; atom "38" ]
                     ; list [ atom "failed"; atom "0" ]
                     ]
                 ]
             ; list
                 [ atom "memo"
                 ; list
                     [ list [ atom "restore"; list [ list [ atom "nodes"; atom "500" ] ] ]
                     ; list [ atom "compute"; list [ list [ atom "nodes"; atom "42" ] ] ]
                     ]
                 ]
             ])
      ]
    in
    Monitor_state.add_trace_events state events;
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII '4', []));
    let summary_lines = sample () in
    printfn
      "has run #7 row: %b"
      (List.exists summary_lines ~f:(fun s ->
         List.for_all
           [ "#7"; "ok"; "2.00s"; "3.0x"; "38/40/0"; "src/foo.ml" ]
           ~f:(fun substring -> Base.String.is_substring s ~substring)));
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    let expanded = sample () in
    printfn
      "shows restart overhead: %b"
      (has_text expanded "Restarts: 1 (overhead 250.0ms)");
    printfn "shows reasons: %b" (has_text expanded "Reasons: src/bar.ml");
    printfn
      "shows memo breakdown: %b"
      (has_text expanded "Memo: 42 computed, 500 restored");
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    let collapsed = sample () in
    printfn "collapsed hides memo: %b" (not (has_text collapsed "Memo:")));
  [%expect
    {|
    has run #7 row: true
    shows restart overhead: true
    shows reasons: true
    shows memo breakdown: true
    collapsed hides memo: true |}]
;;

let build_finish run dur fields =
  parse_trace_event
    (List
       (Atom "build"
        :: Atom "build-finish"
        :: List [ Atom "100"; Atom dur ]
        :: List [ Atom "run_id"; Atom (Int.to_string run) ]
        :: fields))
;;

let%expect_test "Builds sort header from empty history through live updates" =
  with_view ~size:(100, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_active_tab state Builds;
    let header () = List.nth (sample ()) 3 |> Option.value_exn |> String.trim in
    let show label =
      printfn "%s header: %s" label (header ());
      let runs =
        List.filter_map (sample ()) ~f:(fun line ->
          match String.extract_blank_separated_words line with
          | run :: _ when String.contains run '#' -> Some run
          | _ -> None)
      in
      printfn "%s order: %s" label (String.concat ~sep:" " runs)
    in
    show "empty";
    printfn "empty message: %b" (has_text (sample ()) "No build rounds recorded yet.");
    Monitor_state.add_trace_events
      state
      [ build_finish 2 "100" []; build_finish 12 "100" []; build_finish 1 "100" [] ];
    show "finished";
    Monitor_state.add_trace_events
      state
      [ parse_trace_event
          (List
             [ Atom "build"
             ; Atom "build-start"
             ; Atom "100"
             ; List [ Atom "run_id"; Atom "13" ]
             ])
      ];
    show "running";
    Monitor_state.add_trace_events state [ build_finish 13 "200" [] ];
    show "updated";
    let column label =
      let text = header () in
      let pos = Base.String.substr_index_exn text ~pattern:label in
      I.width (I.string A.empty (String.take text pos))
    in
    let labels =
      [ "RUN"; "OUTCOME"; "WALL"; "PROCS"; "PAR"; "RULES(v/d/f)"; "RSS"; "TRIGGER" ]
    in
    let positions = List.map labels ~f:column in
    List.iter labels ~f:(fun label ->
      let arrows =
        match label with
        | "RUN" | "OUTCOME" | "TRIGGER" -> [ "▲"; "▼" ]
        | _ -> [ "▼"; "▲" ]
      in
      List.iter arrows ~f:(fun arrow ->
        let pos = column label, 3 in
        ignore (Renderer.dispatch_mouse renderer (`Press `Left, pos, []));
        ignore (Renderer.dispatch_mouse renderer (`Release, pos, []));
        assert (List.map labels ~f:column = positions);
        assert (Base.String.is_substring (header ()) ~substring:(label ^ " " ^ arrow))));
    printfn "column positions unchanged: true");
  [%expect
    {|
    empty header: RUN ▼   OUTCOME   WALL      PROCS  PAR    RULES(v/d/f)   RSS         TRIGGER
    empty order:
    empty message: true
    finished header: RUN ▼   OUTCOME   WALL      PROCS  PAR    RULES(v/d/f)   RSS         TRIGGER
    finished order: #12 #2 #1
    running header: RUN ▼   OUTCOME   WALL      PROCS  PAR    RULES(v/d/f)   RSS         TRIGGER
    running order: #13 #12 #2 #1
    updated header: RUN ▼   OUTCOME   WALL      PROCS  PAR    RULES(v/d/f)   RSS         TRIGGER
    updated order: #13 #12 #2 #1
    column positions unchanged: true |}]
;;

let%expect_test "Builds empty headers remain clickable at narrow widths" =
  let size width = Dune_monitor.Drawing.Size.of_pair (width, 12) in
  let term_size = Lwd.var (size 8) in
  with_view_at_size term_size (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_active_tab state Builds;
    let header () = List.nth (sample ()) 3 |> Option.value_exn |> String.trim in
    let click x =
      ignore (Renderer.dispatch_mouse renderer (`Press `Left, (x, 3), []));
      ignore (Renderer.dispatch_mouse renderer (`Release, (x, 3), []));
      ignore (sample ())
    in
    printfn "narrow empty: %s" (header ());
    click 4;
    printfn "narrow toggled: %s" (header ());
    Lwd.set term_size (size 96);
    ignore (sample ());
    (* The inactive indicator slot and trailing padding are both clickable. *)
    click 16;
    assert (Base.String.is_substring (header ()) ~substring:"OUTCOME ▲ WALL");
    click 17;
    assert (Base.String.is_substring (header ()) ~substring:"OUTCOME ▼ WALL");
    printfn
      "empty message retained: %b"
      (has_text (sample ()) "No build rounds recorded yet.");
    click 7;
    click 3;
    assert (String.starts_with (header ()) ~prefix:"RUN ▲");
    Monitor_state.add_trace_events
      state
      [ build_finish 3 "100" []; build_finish 1 "100" []; build_finish 2 "100" [] ];
    let show () =
      List.filter_map (sample ()) ~f:(fun line ->
        match String.extract_blank_separated_words line with
        | run :: _ when String.contains run '#' -> Some run
        | _ -> None)
      |> String.concat ~sep:" "
      |> print_endline
    in
    show ();
    ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
    Monitor_state.add_trace_events state [ build_finish 4 "100" [] ];
    show ();
    Lwd.set term_size (size 8);
    printfn "narrow live: %s" (header ());
    Lwd.set term_size (size 96);
    show ());
  [%expect
    {|
    narrow empty: RUN ▼
    narrow toggled: RUN ▲
    empty message retained: true
    #1 #2 #3
    >#1 #2 #3 #4
    narrow live: RUN ▲
    >#1 #2 #3 #4 |}]
;;

let build_path path =
  parse_trace_event
    (list
       [ atom "file_watcher"
       ; atom "changed"
       ; atom "100"
       ; list [ atom "path"; atom path ]
       ])
;;

let build_start run =
  parse_trace_event
    (list
       [ atom "build"
       ; atom "build-start"
       ; atom "100"
       ; list [ atom "run_id"; atom (Int.to_string run) ]
       ; list [ atom "restart"; atom "false" ]
       ])
;;

let%expect_test "Builds filters only retained paths with normal filter editing" =
  with_view ~size:(120, 20) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_active_tab state Builds;
    assert (has_text (sample ()) "/ filter trigger paths");
    assert (has_text (sample ()) "No build rounds recorded yet.");
    Monitor_state.add_trace_events
      state
      ([ build_finish 1 "100" []
       ; build_path "src/first.ml"
       ; build_path "src/Second[1].ml"
       ; build_path "src/first.ml"
       ; build_finish 2 "100" []
       ; build_start 3
       ; parse_trace_event
           (list
              [ atom "build"
              ; atom "build-restart"
              ; atom "100"
              ; list [ atom "run_id"; atom "3" ]
              ; list [ atom "reasons"; list [ atom "src/Second[1].ml changed" ] ]
              ])
       ; build_finish 3 "100" []
       ]
       @ List.init 11 ~f:(fun i -> build_path (Printf.sprintf "cap/p%02d" i))
       @ [ build_finish 4 "100" [] ]);
    ignore (sample ());
    let key key =
      assert (Renderer.dispatch_key renderer key = `Handled);
      ignore (sample ())
    in
    let type_text text = String.iter text ~f:(fun c -> key (`ASCII c, [])) in
    let search text =
      key (`ASCII '/', []);
      key (`ASCII 'u', [ `Ctrl ]);
      type_text text
    in
    search "SECOND[1]";
    assert (has_text (sample ()) "1 matching / 4 recorded builds");
    assert (has_text (sample ()) "Builds (4)");
    key (`Enter, []);
    key (`Enter, []);
    assert (has_text (sample ()) "Triggers: src/first.ml, src/Second[1].ml");
    assert (not (has_text (sample ()) "Reasons:"));
    printfn "non-first path matches literally, case-insensitively; reason excluded";
    search "cap/p10";
    assert (has_text (sample ()) "No matching builds; Esc clear.");
    search "cap/p09";
    assert (has_text (sample ()) "1 matching / 4 recorded builds");
    search "Second.*";
    assert (has_text (sample ()) "No matching builds; Esc clear.");
    printfn "retention cap respected; no regex or synthetic matches";
    search "qb";
    List.iter [ `Tab; `Arrow `Down ] ~f:(fun k -> key (k, []));
    assert (not !quit_called);
    assert (not (has_text (sample ()) "Build targets:"));
    assert (has_text (sample ()) "Filter: qb_");
    key (`Backspace, []);
    assert (has_text (sample ()) "Filter: q_");
    key (`ASCII 'u', [ `Ctrl ]);
    assert (has_text (sample ()) "4 matching / 4 recorded builds");
    type_text "absent";
    key (`Escape, []);
    assert (not (has_text (sample ()) "Filter:"));
    search "cap";
    key (`Enter, []);
    key (`ASCII '/', []);
    assert (has_text (sample ()) "Filter: cap_");
    key (`Escape, []);
    assert (not (has_text (sample ()) "Filter:"));
    assert (has_text (sample ()) "#1");
    printfn "editing captures shortcuts; Backspace, Ctrl-U, Enter, resume, Esc work";
    key (`ASCII 'q', []);
    assert !quit_called;
    printfn "normal-mode quit restored");
  [%expect
    {|
    non-first path matches literally, case-insensitively; reason excluded
    retention cap respected; no regex or synthetic matches
    editing captures shortcuts; Backspace, Ctrl-U, Enter, resume, Esc work
    normal-mode quit restored |}]
;;

let%expect_test "Builds filtered order, hidden selection, expansion and live updates" =
  with_view ~size:(120, 24) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_active_tab state Builds;
    Monitor_state.add_trace_events
      state
      [ build_path "keep/one.ml"
      ; build_finish 1 "3000000000" []
      ; build_path "other/two.ml"
      ; build_finish 2 "2000000000" []
      ; build_path "keep/three.ml"
      ; build_finish 3 "1000000000" []
      ];
    ignore (sample ());
    let key key =
      ignore (Renderer.dispatch_key renderer key);
      ignore (sample ())
    in
    let search text =
      key (`ASCII '/', []);
      key (`ASCII 'u', [ `Ctrl ]);
      String.iter text ~f:(fun c -> key (`ASCII c, []));
      key (`Enter, [])
    in
    let show () =
      List.filter_map (sample ()) ~f:(fun line ->
        match String.extract_blank_separated_words line with
        | run :: _ when String.contains run '#' -> Some run
        | "Triggers:" :: paths -> Some (String.concat ~sep:" " paths)
        | _ -> None)
      |> String.concat ~sep:" "
      |> print_endline
    in
    key (`ASCII 'n', []);
    key (`ASCII 'n', []);
    key (`Enter, []);
    search "keep";
    show ();
    key (`Escape, []);
    show ();
    search "keep";
    key (`Enter, []);
    show ();
    let header_y =
      List.find_mapi (sample ()) ~f:(fun i line ->
        if String.starts_with line ~prefix:"RUN" then Some i else None)
      |> Option.value_exn
    in
    ignore (Renderer.dispatch_mouse renderer (`Press `Left, (18, header_y), []));
    ignore (Renderer.dispatch_mouse renderer (`Release, (18, header_y), []));
    show ();
    key (`ASCII 'N', []);
    key (`Enter, []);
    show ();
    Monitor_state.add_trace_events state [ build_start 4 ];
    show ();
    Monitor_state.add_trace_events state [ build_path "keep/live.ml"; build_start 4 ];
    show ();
    Monitor_state.add_trace_events state [ build_finish 4 "2000000000" [] ];
    show ();
    search "absent";
    key (`Enter, []);
    assert (has_text (sample ()) "No matching builds; Esc clear.");
    key (`Escape, []);
    show ());
  [%expect
    {|
    #3 #1
    #3 >#2 other/two.ml #1
    >#3 keep/three.ml #1
    #1 >#3 keep/three.ml
    >#1 keep/one.ml #3
    >#1 keep/one.ml #3
    >#1 keep/one.ml #3 #4
    >#1 keep/one.ml #4 #3
    >#1 keep/one.ml #4 #2 #3 |}]
;;

let%expect_test "Builds filter feedback when scrolled to the trigger column" =
  with_view ~size:(32, 12) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_active_tab state Builds;
    let add path =
      Monitor_state.add_trace_events state [ build_path path; build_finish 777 "100" [] ];
      ignore (sample ())
    in
    let key k =
      assert (Renderer.dispatch_key renderer (k, []) = `Handled);
      ignore (sample ())
    in
    let scroll dir =
      for _ = 1 to 20 do
        key (`Arrow dir)
      done
    in
    let feedback label =
      let lines = sample () in
      assert (has_text lines "TRIGGER");
      assert (not (has_text lines "0 matching"));
      let message = List.find lines ~f:(String.ends_with ~suffix:"clear.") in
      printfn "%s: [%s]" label (Option.value message ~default:"")
    in
    add "x.ml";
    key `Enter;
    scroll `Right;
    assert (has_text (sample ()) "TRIGGER");
    key (`ASCII '/');
    key (`ASCII 'z');
    feedback "editing";
    key `Enter;
    feedback "applied";
    key `Escape;
    scroll `Left;
    assert (has_text (sample ()) ">#777");
    assert (has_text (sample ()) "Triggers: x.ml");
    key (`ASCII '/');
    key (`ASCII 'x');
    key `Enter;
    scroll `Right;
    assert (has_text (sample ()) "x.ml");
    Monitor_state.add_trace_events
      state
      (List.init 100 ~f:(fun i -> build_finish i "100" []));
    assert (not (has_text (sample ()) "x.ml"));
    feedback "last match evicted";
    key (`ASCII 'n');
    add "x2.ml";
    assert (not (has_text (sample ()) "No matching"));
    scroll `Left;
    assert (has_text (sample ()) "#777");
    assert (not (has_text (sample ()) ">#777"));
    assert (not (has_text (sample ()) "Triggers:")));
  [%expect
    {|
    editing: [No matching builds; Esc clear.]
    applied: [No matching builds; Esc clear.]
    last match evicted: [No matching builds; Esc clear.] |}]
;;

let%expect_test "Builds navigation with no matches then clearing the filter" =
  List.iter [ 'n'; 'N' ] ~f:(fun c ->
    with_view ~size:(96, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
      Monitor_state.set_active_tab state Builds;
      Monitor_state.add_trace_events
        state
        [ build_finish 1 "100" []
        ; build_finish 2 "100" []
        ; build_path "three.ml"
        ; build_finish 3 "100" []
        ];
      ignore (sample ());
      let key k =
        assert (Renderer.dispatch_key renderer (k, []) = `Handled);
        ignore (sample ())
      in
      key `Enter;
      key (`ASCII 'n');
      assert (has_text (sample ()) ">#2");
      assert (has_text (sample ()) "Triggers: three.ml");
      key (`ASCII '/');
      key (`ASCII 'x');
      key `Enter;
      assert (has_text (sample ()) "No matching builds; Esc clear.");
      key (`ASCII c);
      key `Escape;
      assert (has_text (sample ()) "Triggers: three.ml");
      printfn "%c: #2 still selected: %b" c (has_text (sample ()) ">#2")));
  [%expect
    {|
    n: #2 still selected: true
    N: #2 still selected: true |}]
;;

let%expect_test "Builds filter keeps the query tail visible on narrow screens" =
  let size width = Dune_monitor.Drawing.Size.of_pair (width, 12) in
  let term_size = Lwd.var (size 32) in
  with_view_at_size term_size (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_active_tab state Builds;
    ignore (sample ());
    let key k =
      assert (Renderer.dispatch_key renderer (k, []) = `Handled);
      ignore (sample ())
    in
    key (`ASCII '/');
    String.iter "src/filename.ml" ~f:(fun c -> key (`ASCII c));
    assert (has_text (sample ()) "Filter: src/filename.ml_");
    assert (has_text (sample ()) "RUN ▼");
    Lwd.set term_size (size 8);
    assert (has_text (sample ()) "name.ml_");
    key `Enter;
    assert (has_text (sample ()) "ename.ml");
    key (`ASCII '/');
    key `Backspace;
    assert (has_text (sample ()) "ename.m_");
    Lwd.set term_size (size 32);
    assert (has_text (sample ()) "Filter: src/filename.m_"));
  [%expect {| |}]
;;

let%expect_test "Builds filter does not revive evicted or reset rounds by run ID" =
  with_view ~size:(96, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_active_tab state Builds;
    let add path =
      Monitor_state.add_trace_events state [ build_path path; build_finish 777 "100" [] ];
      ignore (sample ())
    in
    let key k =
      assert (Renderer.dispatch_key renderer (k, []) = `Handled);
      ignore (sample ())
    in
    let hide () =
      key `Enter;
      assert (has_text (sample ()) "Triggers:");
      key (`ASCII '/');
      key (`ASCII 'x');
      key `Enter;
      assert (has_text (sample ()) "No matching builds; Esc clear.")
    in
    let reuse () =
      add "x.ml";
      assert (has_text (sample ()) "#777");
      assert (not (has_text (sample ()) ">#777"));
      assert (not (has_text (sample ()) "Triggers:"));
      key `Escape
    in
    add "old.ml";
    hide ();
    Monitor_state.add_trace_events
      state
      (List.init 100 ~f:(fun i -> build_finish i "100" []));
    reuse ();
    Monitor_state.reset_trace state;
    add "old.ml";
    hide ();
    Monitor_state.reset_trace state;
    assert (has_text (sample ()) "0 matching / 0 recorded builds");
    reuse ());
  [%expect {| |}]
;;

let%expect_test "Builds path filter resets scroll only on query changes" =
  with_view ~size:(100, 10) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_active_tab state Builds;
    Monitor_state.add_trace_events
      state
      (List.concat_map
         (List.init 30 ~f:(fun i -> i + 1))
         ~f:(fun run ->
           [ build_path (Printf.sprintf "path/%02d.ml" run); build_finish run "100" [] ]));
    let key k =
      ignore (Renderer.dispatch_key renderer (k, []));
      ignore (sample ())
    in
    ignore (sample ());
    key `End;
    assert (has_text (sample ()) "/ filter trigger paths");
    assert (not (has_text (sample ()) "RUN"));
    key (`ASCII '/');
    String.iter "30.ml" ~f:(fun c -> key (`ASCII c));
    assert (has_text (sample ()) "RUN");
    assert (has_text (sample ()) "#30");
    key `Escape;
    key `End;
    Monitor_state.add_trace_events
      state
      [ build_path "path/31.ml"; build_finish 31 "100" [] ];
    assert (not (has_text (sample ()) "RUN"));
    printfn "hint stays fixed; query resets scroll; ingestion does not");
  [%expect {| hint stays fixed; query resets scroll; ingestion does not |}]
;;

let%expect_test "Builds selection and details with reused and evicted run IDs" =
  with_view ~size:(96, 16) (fun ~state ~renderer ~sample ~quit_called:_ ->
    let finish id count =
      build_finish
        id
        "1000"
        [ List
            [ Atom "process_times"
            ; List [ List [ Atom "count"; Atom (Int.to_string count) ] ]
            ]
        ]
    in
    let show () =
      let marks =
        List.filter_map (sample ()) ~f:(fun line ->
          match String.extract_blank_separated_words line with
          | run :: _outcome :: _wall :: count :: _
            when String.starts_with run ~prefix:">#" -> Some (run ^ ":" ^ count)
          | [ "Processes:"; count ] -> Some ("detail=" ^ count)
          | _ -> None)
      in
      printfn "[%s]" (String.concat ~sep:" " marks)
    in
    Monitor_state.add_trace_events state [ finish 777 1 ];
    Monitor_state.set_active_tab state Builds;
    ignore (sample ());
    let enter () = assert (Renderer.dispatch_key renderer (`Enter, []) = `Handled) in
    enter ();
    Monitor_state.add_trace_events state [ finish 2 2; finish 777 3 ];
    show ();
    (* Evict both occurrences from the bounded history, then reuse the ID. *)
    Monitor_state.add_trace_events state (List.init 100 ~f:(fun i -> finish (i + 3) 0));
    Monitor_state.add_trace_events state [ finish 777 4 ];
    show ();
    enter ();
    show ());
  [%expect
    {|
    [>#777:1 detail=1]
    []
    [>#777:4 detail=4] |}]
;;

let%expect_test "Builds header clicks sort the scrolled table and its keyboard order" =
  let size height = Dune_monitor.Drawing.Size.of_pair (48, height + 1) in
  let term_size = Lwd.var (size 12) in
  with_view_at_size term_size (fun ~state ~renderer ~sample ~quit_called:_ ->
    let finish run dur =
      build_finish
        run
        dur
        [ List
            [ Atom "process_times"
            ; List [ List [ Atom "count"; Atom (Int.to_string run) ] ]
            ]
        ]
    in
    let running =
      parse_trace_event
        (List
           [ Atom "build"
           ; Atom "build-start"
           ; Atom "100"
           ; List [ Atom "run_id"; Atom "4" ]
           ])
    in
    Monitor_state.add_trace_events
      state
      [ finish 12 "3000000000"
      ; finish 1 "3000000000"
      ; finish 2 "200000000"
      ; finish 3 "900000000"
      ; running
      ];
    let key k =
      assert (Renderer.dispatch_key renderer (k, []) = `Handled);
      ignore (sample ())
    in
    let mouse event pos = Renderer.dispatch_mouse renderer (event, pos, []) in
    let click pos =
      ignore (mouse (`Press `Left) pos);
      ignore (mouse `Release pos);
      ignore (sample ())
    in
    let header () = List.nth (sample ()) 3 |> Option.value_exn in
    let show () =
      let rows =
        List.filter_map (sample ()) ~f:(fun line ->
          match String.extract_blank_separated_words line with
          | run :: _ when String.contains run '#' -> Some run
          | "Processes:" :: count :: _ -> Some ("processes=" ^ count)
          | _ -> None)
      in
      printfn "%s" (String.concat ~sep:" " rows)
    in
    ignore (sample ());
    key (`ASCII '4');
    assert (String.starts_with (header ()) ~prefix:"RUN ▼   OUTCOME   WALL");
    show ();
    (* Toggle via the indicator, then via the far edge of the same cell. *)
    click (4, 3);
    assert (String.starts_with (header ()) ~prefix:"RUN ▲   OUTCOME   WALL");
    show ();
    click (7, 3);
    key `Enter;
    show ();
    let scroll_horizontal dir =
      for _ = 1 to 2 do
        assert (mouse (`Press (`Scroll dir)) (47, 11) = `Handled);
        ignore (sample ())
      done
    in
    (* Scroll until WALL is over the RUN cells. *)
    scroll_horizontal `Down;
    let x = String.index (header ()) 'W' |> Option.value_exn in
    assert (x < 8);
    click (x, 3);
    assert (Base.String.is_substring (header ()) ~substring:"WALL ▼");
    scroll_horizontal `Up;
    show ();
    (* Last padding cell before PROCS is still part of WALL. *)
    click (27, 3);
    assert (String.starts_with (header ()) ~prefix:"RUN     OUTCOME   WALL ▲    PROCS");
    show ();
    key (`ASCII 'n');
    show ();
    key (`ASCII 'N');
    key `Enter;
    show ();
    Lwd.set term_size (size 7);
    ignore (sample ());
    let wheel dir =
      assert (mouse (`Press (`Scroll dir)) (18, 3) = `Handled);
      ignore (sample ())
    in
    wheel `Down;
    assert (not (Base.String.is_substring (header ()) ~substring:"WALL"));
    click (18, 3);
    wheel `Up;
    printfn
      "after wheel and non-header click: %b"
      (Base.String.is_substring (header ()) ~substring:"WALL ▲");
    Lwd.set term_size (size 12);
    ignore (sample ());
    click (28, 3);
    assert (Base.String.is_substring (header ()) ~substring:"PROCS ▼");
    show ();
    key (`ASCII 'N');
    key `Enter;
    Monitor_state.add_trace_events state [ finish 4 "500000000" ];
    show ());
  [%expect
    {|
    #12 #4 #3 #2 #1
    #1 #2 #3 #4 #12
    >#12 processes=12 #4 #3 #2 #1
    #1 >#12 processes=12 #3 #2 #4
    #2 #3 #1 >#12 processes=12 #4
    #2 #3 #1 #12 processes=12 >#4
    #2 #3 #1 >#12 #4
    after wheel and non-header click: true
    >#12 #3 #2 #1 #4
    #12 >#4 processes=4 #3 #2 #1 |}]
;;

let%expect_test "Builds sorts displayed labels and optional metrics in both directions" =
  let size = Lwd.var (Dune_monitor.Drawing.Size.of_pair (100, 14)) in
  with_view_at_size size (fun ~state ~renderer ~sample ~quit_called:_ ->
    let changed path =
      parse_trace_event
        (List
           [ Atom "file_watcher"
           ; Atom "changed"
           ; Atom "100"
           ; List [ Atom "path"; Atom path ]
           ])
    in
    let field name value : Csexp.t = List [ Atom name; Atom value ] in
    let record name fields : Csexp.t = List [ Atom name; List fields ] in
    let rules fields = record "rules" fields in
    let rss value = record "rusage" [ field "maxrss" value ] in
    let elapsed value = record "process_times" [ field "elapsed_time" value ] in
    Monitor_state.add_trace_events
      state
      [ changed "a\tz"
      ; build_finish
          1
          "10"
          [ field "outcome" "success"
          ; rules [ field "validated" "5"; field "failed" "1" ]
          ; rss "-1"
          ]
      ; changed "a b"
      ; build_finish
          2
          "10"
          [ rules [ field "validated" "5"; field "discovered" "12"; field "failed" "0" ]
          ; elapsed "0"
          ; rss "0"
          ]
      ; build_finish
          3
          "10"
          [ field "outcome" "okay-and-wider"
          ; rules [ field "validated" "3"; field "discovered" "8"; field "failed" "0" ]
          ; elapsed "20"
          ; rss "2000"
          ]
      ; build_finish 4 "10" [ rules [ field "validated" "9" ]; elapsed "30"; rss "1000" ]
      ];
    Monitor_state.set_active_tab state Builds;
    let column line label =
      let pos = Base.String.substr_index_exn line ~pattern:label in
      I.width (I.string A.empty (String.take line pos))
    in
    let header () = List.nth (sample ()) 3 |> Option.value_exn in
    let wide_row =
      List.find_exn (sample ()) ~f:(fun s ->
        Base.String.is_substring s ~substring:"okay-and-wider")
    in
    assert (column (header ()) "RULES" = column wide_row "3/8/0");
    let click label =
      let pos = column (header ()) label, 3 in
      ignore (Renderer.dispatch_mouse renderer (`Press `Left, pos, []));
      ignore (Renderer.dispatch_mouse renderer (`Release, pos, []));
      List.filter_map (sample ()) ~f:(fun line ->
        match String.extract_blank_separated_words line with
        | run :: _ when String.starts_with run ~prefix:"#" -> Some run
        | _ -> None)
      |> String.concat ~sep:" "
    in
    List.iter [ "OUTCOME"; "TRIGGER"; "RULES"; "PAR"; "RSS" ] ~f:(fun label ->
      let first = click label in
      printfn "%s: %s / %s" label first (click label)));
  [%expect
    {|
    OUTCOME: #4 #2 #1 #3 / #3 #1 #4 #2
    TRIGGER: #2 #1 #4 #3 / #1 #2 #4 #3
    RULES: #2 #1 #3 #4 / #3 #2 #1 #4
    PAR: #4 #3 #2 #1 / #3 #4 #2 #1
    RSS: #3 #4 #2 #1 / #4 #3 #2 #1 |}]
;;

let%expect_test "n/N auto-scrolls selected diagnostic into view and marks promoted files" =
  with_view ~size:(80, 10) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let diags =
      List.init 10 ~f:(fun i ->
        let d = make_diag (i + 1) (Printf.sprintf "diagnostic_item_%d\nline2\nline3" i) in
        if i = 0
        then
          { d with
            promotion = [ { in_build = "/ws/_build/a.ml"; in_source = "/ws/src/a.ml" } ]
          }
        else d)
    in
    ignore
      (Monitor_state.apply_diagnostics
         state
         (List.map diags ~f:(fun d -> Dune_rpc.Private.Diagnostic.Event.Add d)));
    let initial = sample () in
    printfn "initial shows promotable: %b" (has_text initial "[PROMOTABLE]");
    printfn "initial hides item 9: %b" (not (has_text initial "diagnostic_item_9"));
    (* Pressing N wraps to the last diagnostic (item 9) and auto-scrolls it into view *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'N', []));
    let after_prev = sample () in
    printfn "after N shows item 9: %b" (has_text after_prev "diagnostic_item_9");
    (* Pressing n wraps back to item 0 and scrolls back up *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
    let after_next = sample () in
    printfn "after n shows item 0: %b" (has_text after_next "diagnostic_item_0");
    (* Trace promote/promote event marks diagnostic 0 as [PROMOTED] *)
    let promo_ev =
      parse_trace_event
        (list
           [ atom "promote"
           ; atom "promote"
           ; atom "100"
           ; list [ atom "src"; atom "_build/default/src/a.ml" ]
           ; list [ atom "dst"; atom "src/a.ml" ]
           ])
    in
    Monitor_state.add_trace_events state [ promo_ev ];
    let after_promo = sample () in
    printfn "after promote shows PROMOTED: %b" (has_text after_promo "[PROMOTED]");
    (* Next build_start clears promoted state *)
    let start_ev =
      parse_trace_event
        (list
           [ atom "build"
           ; atom "build-start"
           ; atom "200"
           ; list [ atom "run_id"; atom "2" ]
           ])
    in
    Monitor_state.add_trace_events state [ start_ev ];
    let after_start = sample () in
    printfn
      "after build-start resets to PROMOTABLE: %b"
      (has_text after_start "[PROMOTABLE]"));
  [%expect
    {|
    initial shows promotable: true
    initial hides item 9: true
    after N shows item 9: true
    after n shows item 0: true
    after promote shows PROMOTED: true
    after build-start resets to PROMOTABLE: true |}]
;;

let%expect_test "workspace switcher modal lists workspaces and queues selection" =
  with_view ~size:(96, 16) (fun ~state ~renderer ~sample ~quit_called ->
    let module W = Dune_monitor.Workspace_registry.Instance in
    let ws_a : W.t =
      { root = Path.External.of_string "/ws/alpha"
      ; pid = Pid.of_int_exn 1001
      ; where = `Unix "/ws/alpha/_build/.rpc/dune"
      }
    in
    let ws_b : W.t =
      { root = Path.External.of_string "/ws/beta"
      ; pid = Pid.of_int_exn 2002
      ; where = `Unix "/ws/beta/_build/.rpc/dune"
      }
    in
    Monitor_state.set_workspace_root state (Some ws_a.root);
    Monitor_state.set_workspaces state [ ws_a; ws_b ];
    let waiting_lines = sample () in
    printfn
      "waiting status hints W: %b"
      (has_text waiting_lines "2 workspaces available; press 'W' to switch");
    (* Open modal with W *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'W', []));
    let modal_lines = sample () in
    printfn "modal shows Workspaces title: %b" (has_text modal_lines "Workspaces");
    printfn
      "modal marks alpha active: %b"
      (has_text modal_lines "/ws/alpha (pid 1001) [active]");
    (* q closes modal without quitting monitor *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'q', []));
    let closed_lines = sample () in
    printfn
      "q closed modal without quitting: quit=%b title_visible=%b"
      !quit_called
      (has_text closed_lines "Workspaces");
    (* Re-open, move down to beta, press Enter to request switch *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'W', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'j', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    let chosen =
      Lwt_main.run (Monitor_state.next_workspace_switch state) |> Option.value_exn
    in
    printfn
      "switched to: %s (pid %d)"
      (Path.External.to_string chosen.root)
      (Pid.to_int chosen.pid));
  [%expect
    {|
    waiting status hints W: true
    modal shows Workspaces title: true
    modal marks alpha active: true
    q closed modal without quitting: quit=false title_visible=false
    switched to: /ws/beta (pid 2002) |}]
;;

let%expect_test "editor command builder and o/e diagnostic keybindings" =
  let module Editor = Dune_monitor.Editor in
  let env pairs key = List.assoc pairs key in
  let show_opt label = function
    | None -> printfn "%s: none" label
    | Some s -> printfn "%s: %s" label s
  in
  show_opt
    "visual wins"
    (Editor.resolve_editor ~env:(env [ "VISUAL", "nvim"; "EDITOR", "vi" ]));
  show_opt
    "fallback to editor"
    (Editor.resolve_editor ~env:(env [ "VISUAL", "   "; "EDITOR", "emacs -nw" ]));
  show_opt "unset" (Editor.resolve_editor ~env:(env []));
  let ws = Path.External.of_string "/ws" in
  let mk_loc fname lnum : Lexbuf.Loc.t =
    let pos = { Lexing.pos_fname = fname; pos_lnum = lnum; pos_bol = 0; pos_cnum = 0 } in
    { start = pos; stop = pos }
  in
  let show_cmd label editor loc =
    match Editor.target_of_loc ~workspace_root:ws loc with
    | None -> printfn "%s: no target" label
    | Some target ->
      (match Editor.build_command ~editor target with
       | None -> printfn "%s: no cmd" label
       | Some { prog; args } ->
         printfn "%s: %s [%s]" label prog (String.concat ~sep:", " args))
  in
  show_cmd "nvim relative" "nvim -u NONE" (mk_loc "src/foo.ml" 42);
  show_cmd "code goto" "code -w" (mk_loc "/abs/bar.ml" 7);
  show_cmd "hx colon" "hx" (mk_loc "lib/baz.ml" 15);
  show_cmd "no line" "vim" (mk_loc "src/foo.ml" 0);
  show_cmd "empty fname" "vim" (mk_loc "" 5);
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let d_noloc = make_diag 1 "No loc error" in
    let d_loc : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 2 "Located error") with loc = Some (mk_loc "src/main.ml" 19) }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add d_noloc; Add d_loc ]);
    ignore (sample ());
    (* Pressing o without selection shows error toast *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'o', []));
    let lines1 = sample () in
    printfn "toast without selection: %b" (has_text lines1 "Select a diagnostic");
    (* Select d_noloc and press o -> no source location toast *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'o', []));
    let lines2 = sample () in
    printfn "toast without loc: %b" (has_text lines2 "no source location");
    (* Select d_loc and press e -> queues loc *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
    ignore (Renderer.dispatch_key renderer (`ASCII 'e', []));
    let queued = Lwt_main.run (Monitor_state.next_open_loc state) |> Option.value_exn in
    printfn "queued loc: %s:%d" queued.start.pos_fname queued.start.pos_lnum);
  [%expect
    {|
    visual wins: nvim
    fallback to editor: emacs -nw
    unset: none
    nvim relative: nvim [-u, NONE, +42, /ws/src/foo.ml]
    code goto: code [-w, --goto, /abs/bar.ml:7]
    hx colon: hx [/ws/lib/baz.ml:15]
    no line: vim [/ws/src/foo.ml]
    empty fname: no target
    toast without selection: true
    toast without loc: true
    queued loc: src/main.ml:19 |}]
;;

let%expect_test "progress replaces the tab separator without displacing the pane" =
  let term_size = Lwd.var (Dune_monitor.Drawing.Size.of_pair (8, 5)) in
  with_view_at_size term_size (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let progress complete remaining =
      Monitor_state.set_progress
        state
        (In_progress
           { complete
           ; remaining
           ; failed = 0
           ; running_jobs = 0
           ; goals = 1
           ; run = None
           ; started_at = None
           ; action_duration = 0.0
           })
    in
    let show () =
      match sample () with
      | _status :: tabs :: separator :: pane :: _ ->
        printfn "|%s|%s|%s|" tabs separator pane
      | rows -> List.iter rows ~f:(printfn "|%s|")
    in
    progress 0 0;
    show ();
    progress 0 2;
    show ();
    progress 32 32;
    show ();
    progress 33 31;
    show ();
    (* One green edge cell on the default background, then the dim track. *)
    let check_cell x attr glyph =
      let ansi = render_row_with Notty.Cap.ansi ~width:1 in
      let cell = I.crop ~l:x (Renderer.image renderer) in
      assert (String.equal (ansi ~row:2 cell) (ansi ~row:0 (I.string attr glyph)))
    in
    check_cell 4 A.(fg green) "▏";
    check_cell 5 A.(fg lightblack) "░";
    Lwd.set term_size { width = 5; height = 4 };
    show ();
    progress 2 0;
    show ();
    Monitor_state.set_connection state Disconnected;
    show ();
    Monitor_state.set_connection state Connected;
    Monitor_state.set_progress state Waiting;
    show ();
    progress 1 0;
    Lwd.set term_size { width = 1; height = 3 };
    show ());
  [%expect
    {|
    | [1] Dia|――――――――|No diagn|
    | [1] Dia|░░░░░░░░|No diagn|
    | [1] Dia|████░░░░|No diagn|
    | [1] Dia|████▏░░░|No diagn|
    | [1] |██▋░░| ▏   |
    | [1] |█████| ▏   |
    | [1] |―――――| ▏   |
    | [1] |―――――| ▏   |
    |[|
    | |
    |█| |}]
;;

let%expect_test "discovering rules can move the build progress bar backwards" =
  (* Selected live status counts from a fresh build on c340c07a:
     dune build --root . --display progress --cache disabled -j 4
       otherlibs/dune-monitor/src/dune_monitor.cmxa
     After 39/323, skip intermediate updates to the last status (784/785).
     The matching trace reports 785/785 at build-finish, not a status sample. *)
  with_view ~size:(18, 5) (fun ~state ~renderer:_ ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    List.iter
      [ 2, 2; 2, 3; 4, 36; 15, 47; 34, 100; 39, 323; 784, 785 ]
      ~f:(fun (checked, discovered) ->
        Monitor_state.set_progress
          state
          (In_progress
             { complete = checked
             ; remaining = discovered - checked
             ; failed = 0
             ; running_jobs = 0
             ; goals = 1
             ; run = Some 0
             ; started_at = None
             ; action_duration = 0.0
             });
        match sample () with
        | _status :: _tabs :: bar :: _ -> printfn "%d/%d: %s" checked discovered bar
        | _ -> failwith "missing build progress bar"));
  [%expect
    {|
    2/2: ██████████████████
    2/3: ████████████░░░░░░
    4/36: ██░░░░░░░░░░░░░░░░
    15/47: █████▊░░░░░░░░░░░░
    34/100: ██████▏░░░░░░░░░░░
    39/323: ██▏░░░░░░░░░░░░░░░
    784/785: ██████████████████ |}]
;;

let%expect_test "trace header shows server info" =
  with_view ~size:(96, 12) (fun ~state ~renderer:_ ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let init_ev =
      parse_trace_event
        (list
           [ atom "config"
           ; atom "init"
           ; atom "10"
           ; list [ atom "version"; atom "3.22.0" ]
           ; list [ atom "pid"; atom "4321" ]
           ])
    in
    Monitor_state.add_trace_events state [ init_ev ];
    Monitor_state.set_active_tab state Trace;
    let trace_lines = sample () in
    printfn
      "trace header shows server info: %b"
      (has_text trace_lines "Dune 3.22.0 pid=4321"));
  [%expect {| trace header shows server info: true |}]
;;

let%expect_test "jobs tab enriches running jobs from trace and expands slowest actions" =
  with_view ~size:(96, 18) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    Monitor_state.set_now state (Time.of_epoch_secs 110.0);
    Monitor_state.apply_jobs
      state
      [ Start { (make_job 1 5050 "ocamlopt -c bar.ml") with started_at = 105.0 } ];
    Monitor_state.add_trace_events
      state
      [ parse_trace_event
          (list
             [ atom "process"
             ; atom "start"
             ; atom "100"
             ; list [ atom "pid"; atom "5050" ]
             ; list [ atom "prog"; atom "ocamlopt" ]
             ; list [ atom "target_files"; list [ atom "default/bar.cmx" ] ]
             ; list [ atom "job_slots"; atom "2" ]
             ; list [ atom "queued"; atom "15000000" ]
             ; list [ atom "categories"; list [ atom "ocaml" ] ]
             ])
      ; parse_trace_event
          (list
             [ atom "process"
             ; atom "finish"
             ; list [ atom "200"; atom "2500000000" ]
             ; list [ atom "pid"; atom "4040" ]
             ; list [ atom "prog"; atom "/usr/bin/ocamlopt" ]
             ; list [ atom "process_args"; list [ atom "-c"; atom "slow.ml" ] ]
             ; list [ atom "dir"; atom "_build/default" ]
             ; list [ atom "target_files"; list [ atom "default/slow.cmx" ] ]
             ; list [ atom "stderr"; atom "warning 26: unused" ]
             ; list
                 [ atom "rusage"
                 ; list [ list [ atom "user_cpu_time"; atom "2100000000" ] ]
                 ]
             ])
      ];
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII '2', []));
    let lines = sample () in
    printfn
      "enriched live job shown: %b"
      (List.exists lines ~f:(fun s ->
         List.for_all
           [ "5050"; "target=default/bar.cmx"; "slots=2"; "queued=15.0ms" ]
           ~f:(fun substring -> Base.String.is_substring s ~substring)));
    printfn
      "slowest section shown: %b"
      (List.exists lines ~f:(fun s ->
         Base.String.is_substring s ~substring:"2.50s"
         && Base.String.is_substring s ~substring:"ocamlopt -> default/slow.cmx"));
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    let expanded = sample () in
    printfn
      "detail shows command: %b"
      (has_text expanded "Command: /usr/bin/ocamlopt -c slow.ml");
    printfn "detail shows stderr: %b" (has_text expanded "warning 26: unused"));
  [%expect
    {|
    enriched live job shown: true
    slowest section shown: true
    detail shows command: true
    detail shows stderr: true |}]
;;

let%expect_test "promoted badge ignores staged diffs and matches workspace-relative path" =
  with_view ~size:(80, 14) (fun ~state ~renderer:_ ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    Monitor_state.set_workspace_root state (Some (Path.External.of_string "/ws"));
    let d_sub =
      { (make_diag 1 "subdir_dune_diff") with
        promotion = [ { in_build = "/ws/_build/src/dune"; in_source = "/ws/src/dune" } ]
      }
    in
    let d_root =
      { (make_diag 2 "root_dune_diff") with
        promotion = [ { in_build = "/ws/_build/dune"; in_source = "/ws/dune" } ]
      }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add d_sub; Add d_root ]);
    let count_badge lines badge =
      List.filter lines ~f:(fun s -> Base.String.is_substring s ~substring:badge)
      |> List.length
    in
    let show label =
      let lines = sample () in
      printfn
        "%s: promoted=%d promotable=%d"
        label
        (count_badge lines "[PROMOTED]")
        (count_badge lines "[PROMOTABLE]")
    in
    let promo_ev ~ts ~how dst =
      let fields =
        [ Csexp.List [ Atom "src"; Atom ("_build/default/" ^ dst) ]
        ; Csexp.List [ Atom "dst"; Atom dst ]
        ]
        @
        match how with
        | None -> []
        | Some h -> [ Csexp.List [ Atom "how"; Atom h ] ]
      in
      Trace_event.of_sexp
        (Csexp.List (Atom "promote" :: Atom "promote" :: Atom (Int.to_string ts) :: fields))
      |> Option.value_exn
    in
    show "initial";
    Monitor_state.add_trace_events
      state
      [ promo_ev ~ts:100 ~how:(Some "staged") "src/dune" ];
    show "after staged src/dune";
    Monitor_state.add_trace_events state [ promo_ev ~ts:200 ~how:None "dune" ];
    show "after promoting root dune";
    Monitor_state.add_trace_events
      state
      [ promo_ev ~ts:300 ~how:(Some "direct") "src/dune" ];
    show "after promoting src/dune");
  [%expect
    {|
    initial: promoted=0 promotable=2
    after staged src/dune: promoted=0 promotable=2
    after promoting root dune: promoted=1 promotable=1
    after promoting src/dune: promoted=2 promotable=0 |}]
;;

let%expect_test "builds tab handles unsanitized Build_outcome.Other" =
  with_view ~size:(96, 12) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let ev =
      parse_trace_event
        (list
           [ atom "build"
           ; atom "build-finish"
           ; list [ atom "200"; atom "1000000000" ]
           ; list [ atom "run_id"; atom "1" ]
           ; list [ atom "outcome"; atom "bad\noutcome" ]
           ])
    in
    Monitor_state.add_trace_events state [ ev ];
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII '4', []));
    try
      let lines = sample () in
      printfn "rendered cleanly: %b" (has_text lines "bad outcome")
    with
    | Invalid_argument _ -> printfn "crashed: Invalid_argument");
  [%expect {| rendered cleanly: true |}]
;;

let%expect_test "shutdown confirmation cancels on pane keys instead of staying armed" =
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "Err") ]);
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'X', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'j', []));
    let after_j = sample () in
    printfn "cancelled after j: %b" (has_text after_j "Shutdown cancelled.");
    ignore (Renderer.dispatch_key renderer (`ASCII 'X', []));
    ignore (sample ());
    let pending =
      match Lwt.state (Monitor_state.next_action state) with
      | Lwt.Return (Some Monitor_state.Action.Shutdown) -> "shutdown"
      | Lwt.Return (Some _) -> "other"
      | Lwt.Return None -> "eof"
      | Lwt.Sleep -> "none"
      | Lwt.Fail _ -> "fail"
    in
    printfn "action after second X: %s" pending);
  [%expect
    {|
    cancelled after j: true
    action after second X: none |}]
;;

let%expect_test
    "p on other tab, stale Enter on diagnostics/builds, and d on collapsed diag"
  =
  let dir = Temp.create Dir ~prefix:"dune-monitor-stale" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let src = Filename.concat (Path.to_absolute_filename dir) "a.ml" in
       let dst = Filename.concat (Path.to_absolute_filename dir) "a.ml.new" in
       Result.ok_exn (Io.String_path.write_file src "before\n");
       Result.ok_exn (Io.String_path.write_file dst "after\n");
       with_view ~size:(80, 16) (fun ~state ~renderer ~sample ~quit_called:_ ->
         Monitor_state.set_connection state Connected;
         let d1 : Dune_rpc.Private.Diagnostic.t =
           { (make_diag 1 "Diff error") with
             promotion = [ { in_build = dst; in_source = src } ]
           }
         in
         ignore (Monitor_state.apply_diagnostics state [ Add d1 ]);
         ignore (sample ());
         ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
         (* Collapse d1, then press d: diff preview should become visible *)
         ignore (Renderer.dispatch_key renderer (`Enter, []));
         ignore (sample ());
         ignore (Renderer.dispatch_key renderer (`ASCII 'd', []));
         let after_d = sample () in
         printfn "diff visible on collapsed diag: %b" (has_text after_d "+after");
         (* Toggle diff preview off before removing d1 to avoid Lwd mutation warning *)
         ignore (Renderer.dispatch_key renderer (`ASCII 'd', []));
         ignore (sample ());
         (* Switch to Jobs tab, delete d1, then press p *)
         ignore (Renderer.dispatch_key renderer (`ASCII '2', []));
         ignore (sample ());
         ignore (Monitor_state.apply_diagnostics state [ Remove d1 ]);
         ignore (sample ());
         ignore (Renderer.dispatch_key renderer (`ASCII 'p', []));
         let p_action =
           match Lwt.state (Monitor_state.next_action state) with
           | Lwt.Return (Some (Monitor_state.Action.Promote_files _)) -> "promote"
           | Lwt.Return (Some _) -> "other"
           | Lwt.Return None -> "eof"
           | Lwt.Sleep -> "none"
           | Lwt.Fail _ -> "fail"
         in
         printfn "action after p on Jobs tab: %s" p_action;
         (* Return to Diagnostics with d1 gone; stale Enter must not be handled *)
         ignore (Renderer.dispatch_key renderer (`ASCII '1', []));
         ignore (sample ());
         printfn
           "stale Enter handled on Diagnostics: %b"
           (Renderer.dispatch_key renderer (`Enter, []) = `Handled);
         (* Builds tab: select run #1, reset_trace, add run #2, press Enter *)
         let mk_finish id =
           parse_trace_event
             (list
                [ atom "build"
                ; atom "build-finish"
                ; list [ atom "100"; atom "1000000000" ]
                ; list [ atom "run_id"; atom (Int.to_string id) ]
                ; list [ atom "outcome"; atom "success" ]
                ])
         in
         Monitor_state.add_trace_events state [ mk_finish 1 ];
         ignore (Renderer.dispatch_key renderer (`ASCII '4', []));
         ignore (sample ());
         ignore (Renderer.dispatch_key renderer (`ASCII 'n', []));
         ignore (sample ());
         Monitor_state.reset_trace state;
         Monitor_state.add_trace_events state [ mk_finish 2 ];
         ignore (sample ());
         ignore (Renderer.dispatch_key renderer (`Enter, []));
         let builds_after_enter = sample () in
         printfn
           "new run expanded after stale selected_run: %b"
           (has_text builds_after_enter "No additional round details.")));
  [%expect
    {|
    diff visible on collapsed diag: true
    action after p on Jobs tab: none
    stale Enter handled on Diagnostics: false
    new run expanded after stale selected_run: true |}]
;;

let%expect_test "workspace switcher clamps selection on shrink and captures mouse" =
  with_view ~size:(96, 16) (fun ~state ~renderer ~sample ~quit_called ->
    let module W = Dune_monitor.Workspace_registry.Instance in
    let mk_ws i : W.t =
      { root = Path.External.of_string (Printf.sprintf "/ws/%d" i)
      ; pid = Pid.of_int_exn (1000 + i)
      ; where = `Unix (Printf.sprintf "/ws/%d/_build/.rpc/dune" i)
      }
    in
    let ws = List.init 5 ~f:mk_ws in
    Monitor_state.set_workspaces state ws;
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'W', []));
    ignore (sample ());
    for _ = 1 to 4 do
      ignore (Renderer.dispatch_key renderer (`ASCII 'j', []))
    done;
    ignore (sample ());
    (* Shrink from 5 to 2 workspaces; visual selection is index 1, pressing k should go to 0 *)
    Monitor_state.set_workspaces state [ mk_ws 0; mk_ws 1 ];
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'k', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    ignore (sample ());
    let chosen =
      Lwt_main.run (Monitor_state.next_workspace_switch state) |> Option.value_exn
    in
    printfn "chosen after shrink+k: %s" (Path.External.to_string chosen.root);
    (* Open Workspace_switcher and click [?] button at (1, 0) *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'W', []));
    ignore (sample ());
    ignore (Renderer.dispatch_mouse renderer (`Press `Left, (1, 0), []));
    let after_click = sample () in
    printfn "help opened over switcher: %b" (has_text after_click "Press 'q'");
    (* Dismiss help if opened, then press q: switcher should close without quitting *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'x', []));
    let after_x = sample () in
    printfn
      "after x: help=%b switcher=%b"
      (has_text after_x "Press 'q'")
      (has_text after_x "Workspaces");
    ignore (Renderer.dispatch_key renderer (`ASCII 'q', []));
    let after_q = sample () in
    printfn
      "after q: quit=%b help=%b switcher=%b"
      !quit_called
      (has_text after_q "Press 'q'")
      (has_text after_q "Workspaces"));
  [%expect
    {|
    chosen after shrink+k: /ws/0
    help opened over switcher: false
    after x: help=false switcher=true
    after q: quit=false help=false switcher=false |}]
;;

let%expect_test "vertical overflow does not trigger spurious horizontal scrollbar" =
  with_view ~size:(80, 9) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let diags = List.init 5 ~f:(fun i -> make_diag (i + 1) (Printf.sprintf "err %d" i)) in
    ignore
      (Monitor_state.apply_diagnostics
         state
         (List.map diags ~f:(fun d -> Dune_rpc.Private.Diagnostic.Event.Add d)));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'l', []));
    let diag_lines = sample () in
    printfn
      "diagnostics shifted horizontally on l: %b"
      (not (has_text diag_lines "[-][1/5]"));
    let jobs =
      List.init 10 ~f:(fun i ->
        Dune_rpc.Private.Job.Event.Start
          { id = Dune_rpc.Private.Job.Id.create (i + 1)
          ; pid = 100 + i
          ; description = Pp.verbatim (Printf.sprintf "cmd %d" i)
          ; started_at = float_of_int i
          })
    in
    Monitor_state.apply_jobs state jobs;
    ignore (Renderer.dispatch_key renderer (`ASCII '2', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'l', []));
    let job_lines = sample () in
    printfn "jobs shifted horizontally on l: %b" (not (has_text job_lines "PID"));
    let builds =
      List.init 10 ~f:(fun i ->
        parse_trace_event
          (list
             [ atom "build"
             ; atom "build-finish"
             ; list [ atom "100"; atom "1000000000" ]
             ; list [ atom "run_id"; atom (Int.to_string (i + 1)) ]
             ; list [ atom "outcome"; atom "success" ]
             ]))
    in
    Monitor_state.add_trace_events state builds;
    ignore (Renderer.dispatch_key renderer (`ASCII '4', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'l', []));
    let build_lines = sample () in
    printfn "builds shifted horizontally on l: %b" (not (has_text build_lines "RUN")));
  [%expect
    {|
    diagnostics shifted horizontally on l: false
    jobs shifted horizontally on l: false
    builds shifted horizontally on l: false |}]
;;

let%expect_test
    "promo_diff distinguishes newline/CRLF/missing diffs and orders -old before +new"
  =
  let module Promo_diff = Dune_monitor.Promo_diff in
  let dir = Temp.create Dir ~prefix:"dune-monitor-pdiff" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let path name = Filename.concat (Path.to_absolute_filename dir) name in
       let show_line = function
         | Promo_diff.Header _ -> None
         | Hunk s -> Some ("Hunk: " ^ s)
         | Context s -> Some ("Ctx: " ^ s)
         | Removed s -> Some ("Del: " ^ s)
         | Added s -> Some ("Add: " ^ s)
         | Note s -> Some ("Note: " ^ s)
       in
       let show label ~in_source ~in_build =
         let lines =
           Promo_diff.of_promotion { in_source; in_build } |> List.filter_map ~f:show_line
         in
         printfn "%s: %s" label (String.concat ~sep:" | " lines)
       in
       let f_nl = path "nl.txt" in
       let f_nonl = path "nonl.txt" in
       let f_crlf = path "crlf.txt" in
       let f_empty = path "empty.txt" in
       let f_missing = path "missing.txt" in
       let f_old = path "old.txt" in
       let f_new = path "new.txt" in
       Result.ok_exn (Io.String_path.write_file f_nl "foo\n");
       Result.ok_exn (Io.String_path.write_file f_nonl "foo");
       Result.ok_exn (Io.String_path.write_file f_crlf "foo\r\n");
       Result.ok_exn (Io.String_path.write_file f_empty "");
       Result.ok_exn (Io.String_path.write_file f_old "a\nold\nc\n");
       Result.ok_exn (Io.String_path.write_file f_new "a\nnew\nc\n");
       let f_fifo = path "pipe.fifo" in
       Unix.mkfifo f_fifo 0o600;
       show "trailing nl" ~in_source:f_nl ~in_build:f_nonl;
       show "crlf vs lf" ~in_source:f_crlf ~in_build:f_nl;
       show "missing vs empty" ~in_source:f_missing ~in_build:f_empty;
       show "replace order" ~in_source:f_old ~in_build:f_new;
       show "fifo rejected" ~in_source:f_fifo ~in_build:f_new);
  [%expect
    {|
    trailing nl: Note: (files differ only in trailing newline: removed in build target)
    crlf vs lf: Note: (files differ only in line endings: CRLF vs LF)
    missing vs empty: Note: (source file missing; build target is empty)
    replace order: Hunk: @@ -1 +1 @@ | Ctx: a | Del: old | Add: new | Ctx: c
    fifo rejected: Note: Cannot read source: not a regular file |}]
;;

let%expect_test "trace view unpauses across reset_trace" =
  with_view ~size:(100, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    Monitor_state.set_active_tab state Trace;
    let mk_ev name =
      parse_trace_event
        (list [ atom "cache"; atom "hit"; atom "100"; list [ atom "head"; atom name ] ])
    in
    Monitor_state.add_trace_events state [ mk_ev "before_reset.cmi" ];
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII ' ', []));
    ignore (sample ());
    Monitor_state.reset_trace state;
    Monitor_state.add_trace_events state [ mk_ev "after_reset.cmi" ];
    let lines = sample () in
    printfn "paused after reset: %b" (has_text lines "[PAUSED");
    printfn "new event visible after reset: %b" (has_text lines "after_reset.cmi"));
  [%expect
    {|
    paused after reset: false
    new event visible after reset: true |}]
;;

let%expect_test "jobs header, trace header, and server info modal display RPC server_info"
  =
  let module Server_info = Dune_rpc.Private.Server_info in
  with_view ~size:(96, 20) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    Monitor_state.set_now state (Time.of_epoch_secs 110.0);
    Monitor_state.apply_jobs
      state
      [ Start
          { id = Dune_rpc.Private.Job.Id.create 1
          ; pid = 5150
          ; description = Pp.verbatim "ocamlopt -c a.ml"
          ; started_at = 108.0
          }
      ];
    let info : Server_info.t =
      { watch_mode = `Eager
      ; concurrency = 8
      ; auto_promote = true
      ; stop_on_first_error = false
      ; contexts =
          [ { name = "default"; profile = "dev" }
          ; { name = "release"; profile = "release" }
          ]
      ; clients = [ "monitor_cmd"; "ocamllsp" ]
      }
    in
    Monitor_state.set_server_info state (Some info);
    Monitor_state.set_active_tab state Jobs;
    let jobs_lines = sample () in
    printfn "tab bar shows Jobs (1/8): %b" (has_text jobs_lines "[2] Jobs (1/8)");
    printfn
      "jobs header shows capacity and eager badge: %b"
      (List.exists jobs_lines ~f:(fun s ->
         Base.String.is_substring s ~substring:"Running jobs (1/8)"
         && Base.String.is_substring s ~substring:"[watch:eager]"));
    (* Trace header also shows mode and -j *)
    Monitor_state.set_active_tab state Trace;
    let trace_lines = sample () in
    printfn
      "trace header shows watch:eager -j 8: %b"
      (has_text trace_lines "watch:eager -j 8");
    (* Check passive and batch mode labels *)
    Monitor_state.set_server_info state (Some { info with watch_mode = `Passive });
    Monitor_state.set_active_tab state Jobs;
    let passive_lines = sample () in
    printfn
      "jobs header shows passive badge: %b"
      (has_text passive_lines "[watch:passive]");
    Monitor_state.set_server_info state (Some { info with watch_mode = `None });
    let batch_lines = sample () in
    printfn "jobs header shows batch badge: %b" (has_text batch_lines "[batch]");
    Monitor_state.set_server_info state (Some info);
    (* Open Server Info modal with 'I' *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'I', []));
    let modal_lines = sample () in
    let refresh1 = Lwt_main.run (Monitor_state.next_server_info_refresh state) in
    printfn "opening modal queued refresh: %b" (Option.is_some refresh1);
    printfn "modal title visible: %b" (has_text modal_lines "Server Info");
    printfn
      "modal shows mode and concurrency: %b"
      (has_text modal_lines "Mode: watch:eager"
       && has_text modal_lines "Concurrency: -j 8");
    printfn
      "modal shows flags: %b"
      (has_text modal_lines "auto-promote=on, stop-on-first-error=off");
    printfn
      "modal shows contexts: %b"
      (has_text modal_lines "default (dev), release (release)");
    printfn
      "modal shows clients: %b"
      (has_text modal_lines "Clients (2):"
       && has_text modal_lines "- monitor_cmd"
       && has_text modal_lines "- ocamllsp");
    (* Pressing 'r' inside modal queues another refresh *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'r', []));
    let refresh2 = Lwt_main.run (Monitor_state.next_server_info_refresh state) in
    printfn "r inside modal queued refresh: %b" (Option.is_some refresh2);
    (* Pressing 'q' closes modal without quitting *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'q', []));
    let after_q = sample () in
    printfn
      "q closed modal without quitting: quit=%b title_visible=%b"
      !quit_called
      (has_text after_q "Server Info");
    (* Re-open and dismiss with mouse click *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'I', []));
    ignore (sample ());
    ignore (Renderer.dispatch_mouse renderer (`Press `Left, (10, 5), []));
    let after_click = sample () in
    printfn "mouse click dismissed modal: %b" (not (has_text after_click "Server Info"));
    (* When server_info is unavailable, modal explains cleanly *)
    Monitor_state.set_server_info state None;
    ignore (Renderer.dispatch_key renderer (`ASCII 'I', []));
    let unavail_lines = sample () in
    printfn
      "unavailable message shown: %b"
      (has_text unavail_lines "Server info unavailable");
    ignore (Renderer.dispatch_key renderer (`Escape, []));
    ignore (sample ());
    (* Help screen documents 'I' info *)
    ignore (Renderer.dispatch_key renderer (`ASCII '?', []));
    let help_lines = sample () in
    printfn "help documents 'I' info: %b" (has_text help_lines "'I' info"));
  [%expect
    {|
    tab bar shows Jobs (1/8): true
    jobs header shows capacity and eager badge: true
    trace header shows watch:eager -j 8: true
    jobs header shows passive badge: true
    jobs header shows batch badge: true
    opening modal queued refresh: true
    modal title visible: true
    modal shows mode and concurrency: true
    modal shows flags: true
    modal shows contexts: true
    modal shows clients: true
    r inside modal queued refresh: true
    q closed modal without quitting: quit=false title_visible=false
    mouse click dismissed modal: true
    unavailable message shown: true
    help documents 'I' info: true |}]
;;

let%expect_test "live concurrency display and +/- keybindings" =
  with_view ~size:(96, 16) (fun ~state ~renderer ~sample ~quit_called:_ ->
    let next_action () =
      let p = Monitor_state.next_action state in
      match Lwt.state p with
      | Lwt.Return (Some a) -> Some a
      | _ ->
        Lwt.cancel p;
        None
    in
    let show_action = function
      | None -> "none"
      | Some (Monitor_state.Action.Set_concurrency n) ->
        Printf.sprintf "Set_concurrency(%d)" n
      | Some _ -> "other"
    in
    Monitor_state.set_connection state Connected;
    Monitor_state.set_progress state Success;
    ignore (sample ());
    (* Before concurrency is known (e.g. older server), pressing '+' shows toast *)
    ignore (Renderer.dispatch_key renderer (`ASCII '+', []));
    let lines_unavail = sample () in
    printfn
      "unavailable toast: %b"
      (has_text lines_unavail "Live concurrency control unavailable");
    Monitor_state.set_toast state None;
    Monitor_state.set_concurrency state (Some 2);
    Monitor_state.set_active_tab state Jobs;
    let jobs_lines = sample () in
    printfn "status has -j 2: %b" (has_text jobs_lines "[-j 2]");
    printfn "jobs header has -j 2: %b" (has_text jobs_lines "Jobs: 0 / -j 2");
    (* '+' increments to 3 *)
    ignore (Renderer.dispatch_key renderer (`ASCII '+', []));
    printfn "plus: %s" (show_action (next_action ()));
    (* '-' decrements to 1 *)
    ignore (Renderer.dispatch_key renderer (`ASCII '-', []));
    printfn "minus from 2: %s" (show_action (next_action ()));
    (* '-' at -j 1 clamps and sets info toast without queueing action *)
    Monitor_state.set_concurrency state (Some 1);
    ignore (Renderer.dispatch_key renderer (`ASCII '-', []));
    printfn "minus at 1 action: %s" (show_action (next_action ()));
    let min_lines = sample () in
    printfn "min toast: %b" (has_text min_lines "minimum (-j 1)");
    (* Help screen documents concurrency controls *)
    ignore (Renderer.dispatch_key renderer (`ASCII '?', []));
    let help_lines = sample () in
    printfn
      "help mentions concurrency: %b"
      (has_text help_lines "'+'/'-' adjust concurrency (-j)"));
  [%expect
    {|
    unavailable toast: true
    status has -j 2: true
    jobs header has -j 2: true
    plus: Set_concurrency(3)
    minus from 2: Set_concurrency(1)
    minus at 1 action: none
    min toast: true
    help mentions concurrency: true |}]
;;

let%expect_test "b opens build target prompt with editing, presets, cancel, and submit" =
  with_view ~size:(96, 20) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    ignore (sample ());
    let type_text s =
      String.iter s ~f:(fun c -> ignore (Renderer.dispatch_key renderer (`ASCII c, [])))
    in
    (* Help screen mentions 'b' build *)
    ignore (Renderer.dispatch_key renderer (`ASCII '?', []));
    let help_lines = sample () in
    printfn "help mentions b build: %b" (has_text help_lines "'b' build");
    ignore (Renderer.dispatch_key renderer (`Escape, []));
    ignore (sample ());
    (* Typing 'b' while filter bar is editing does not open Build Targets *)
    ignore (Renderer.dispatch_key renderer (`ASCII '/', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'b', []));
    let filter_lines = sample () in
    printfn "filter captures b: %b" (not (has_text filter_lines "Build Targets"));
    ignore (Renderer.dispatch_key renderer (`Escape, []));
    ignore (sample ());
    (* Press b to open Build Targets modal *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'b', []));
    let modal_lines = sample () in
    printfn "modal visible: %b" (has_text modal_lines "Build Targets");
    (* Mouse click does not leak to tab bar behind modal *)
    ignore (Renderer.dispatch_mouse renderer (`Press `Left, (25, 1), []));
    ignore (sample ());
    let tab_root = Lwd.observe (Monitor_state.active_tab state) in
    printfn
      "tab unchanged on click: %b"
      (Monitor_state.Tab.equal (Lwd.quick_sample tab_root) Diagnostics);
    Lwd.quick_release tab_root;
    (* Enter on empty input keeps modal open *)
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    let still_open = sample () in
    printfn "empty enter keeps modal open: %b" (has_text still_open "Build Targets");
    (* Typing 'q' does not quit; Backspace and Ctrl-U edit input; Esc cancels *)
    type_text "qux";
    ignore (Renderer.dispatch_key renderer (`Backspace, []));
    let after_bs = sample () in
    printfn
      "typed q without quit and backspaced: quit=%b has_qu=%b"
      !quit_called
      (has_text after_bs "Target(s): qu_");
    ignore (Renderer.dispatch_key renderer (`ASCII 'u', [ `Ctrl ]));
    let after_ctrl_u = sample () in
    printfn "ctrl-u cleared input: %b" (has_text after_ctrl_u "Target(s): _");
    ignore (Renderer.dispatch_key renderer (`Escape, []));
    let after_esc = sample () in
    printfn "esc closed modal: %b" (not (has_text after_esc "Build Targets"));
    (* Re-open, cycle presets with Tab, submit @check *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'b', []));
    ignore (sample ());
    ignore (Renderer.dispatch_key renderer (`Tab, []));
    let after_tab = sample () in
    printfn "tab selected @check: %b" (has_text after_tab "Target(s): @check_");
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    ignore (sample ());
    (* Re-open, type multiple targets, submit *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'b', []));
    ignore (sample ());
    type_text "  @all   bin/main.exe  ";
    ignore (Renderer.dispatch_key renderer (`Enter, []));
    let after_submit = sample () in
    printfn "submit closed modal: %b" (not (has_text after_submit "Build Targets"));
    let show = function
      | Some (Monitor_state.Action.Build_targets ts) -> String.concat ~sep:", " ts
      | _ -> "unexpected"
    in
    let a1 = Lwt_main.run (Monitor_state.next_action state) in
    let a2 = Lwt_main.run (Monitor_state.next_action state) in
    printfn "queued 1: %s" (show a1);
    printfn "queued 2: %s" (show a2));
  [%expect
    {|
    help mentions b build: true
    filter captures b: true
    modal visible: true
    tab unchanged on click: true
    empty enter keeps modal open: true
    typed q without quit and backspaced: quit=false has_qu=true
    ctrl-u cleared input: true
    esc closed modal: true
    tab selected @check: true
    submit closed modal: true
    queued 1: @check
    queued 2: @all, bin/main.exe |}]
;;

let%expect_test "Unicode target input round-trips and backspaces" =
  with_view ~size:(120, 20) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let key key = ignore (Renderer.dispatch_key renderer key) in
    ignore (sample ());
    key (`ASCII 'b', []);
    ignore (sample ());
    let targets = [ "lib/café/東京😀.exe"; "src/café.ml"; "@check" ] in
    let text = String.concat ~sep:" " targets in
    type_utf_8 renderer text;
    key (`Uchar (Uchar.of_int 0xe9), [ `Ctrl ]);
    printfn "prompt exact: %b" (has_text (sample ()) ("Target(s): " ^ text ^ "_"));
    key (`Enter, []);
    (match Lwt.state (Monitor_state.next_action state) with
     | Lwt.Return (Some (Monitor_state.Action.Build_targets actual)) ->
       printfn "queued: %s" (String.concat ~sep:", " actual);
       printfn "round-trip exact: %b" (List.equal String.equal targets actual)
     | _ -> print_endline "no build targets queued");
    ignore (sample ());
    key (`ASCII 'b', []);
    ignore (sample ());
    key (`Tab, []);
    type_utf_8 renderer "é";
    key (`Arrow `Down, []);
    printfn
      "typing clears preset selection: %b"
      (has_text (sample ()) "Target(s): @check_");
    key (`ASCII 'u', [ `Ctrl ]);
    type_utf_8 renderer "bin/xé界😀";
    List.iter
      [ "bin/xé界😀"; "bin/xé界"; "bin/xé"; "bin/x"; "bin/"; "bin"; "bi"; "b"; ""; "" ]
      ~f:(fun text ->
        printfn
          "backspace: %S exact=%b"
          text
          (has_text (sample ()) ("Target(s): " ^ text ^ "_"));
        key (`Backspace, []));
    key (`Escape, []);
    printfn "cancelled: %b" (not (has_text (sample ()) "Build Targets")));
  [%expect
    {|
    prompt exact: true
    queued: lib/café/東京😀.exe, src/café.ml, @check
    round-trip exact: true
    typing clears preset selection: true
    backspace: "bin/x\195\169\231\149\140\240\159\152\128" exact=true
    backspace: "bin/x\195\169\231\149\140" exact=true
    backspace: "bin/x\195\169" exact=true
    backspace: "bin/x" exact=true
    backspace: "bin/" exact=true
    backspace: "bin" exact=true
    backspace: "bi" exact=true
    backspace: "b" exact=true
    backspace: "" exact=true
    backspace: "" exact=true
    cancelled: true
    |}]
;;
