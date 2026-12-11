open Stdune
open Test_helpers
module Monitor_state = Dune_monitor.Monitor_state
module View = Dune_monitor.View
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

let has_line_with lines subs =
  List.exists lines ~f:(fun s ->
    List.for_all subs ~f:(fun substring -> Base.String.is_substring s ~substring))
;;

let press renderer k = ignore (Renderer.dispatch_key renderer (k, []))
let press_char renderer c = press renderer (`ASCII c)
let type_text renderer s = String.iter s ~f:(press_char renderer)
let click renderer pos = ignore (Renderer.dispatch_mouse renderer (`Press `Left, pos, []))

let try_next_action state =
  let p = Monitor_state.next_action state in
  match Lwt.state p with
  | Lwt.Return a -> Some a
  | Lwt.Sleep ->
    Lwt.cancel p;
    None
  | Lwt.Fail exn -> raise exn
;;

let show_action = function
  | Monitor_state.Action.Build_targets ts -> "build:" ^ String.concat ~sep:"+" ts
  | Promote_files fs -> "promote:" ^ String.concat ~sep:"," fs
  | Promote_all -> "promote_all"
  | Format -> "format"
  | Runtest -> "runtest"
  | Flush_file_watcher -> "flush"
  | Shutdown -> "shutdown"
  | Set_concurrency n -> Printf.sprintf "Set_concurrency(%d)" n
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
      press renderer key;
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
        (In_progress.to_progress
           { In_progress.default with
             complete = count
           ; remaining = count
           ; running_jobs = 1
           ; goals = 1
           })
    in
    List.iter [ 9; 100_000; 9 ] ~f:(fun count ->
      progress count;
      show ());
    let click_top x = Renderer.dispatch_mouse renderer (`Press `Left, (x, 0), []) in
    List.iter [ 59; 5; 4; 3; 2; 1 ] ~f:(fun width ->
      Lwd.set term_size (size width);
      show ());
    assert (click_top 0 = `Handled);
    ignore (sample ());
    press renderer `Escape;
    Lwd.set term_size (size 60);
    ignore (sample ());
    printfn "gap handles click: %b" (click_top 3 = `Handled));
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
    for _ = 1 to 4 do
      ignore (sample ());
      ignore (Renderer.dispatch_key renderer (`Tab, [ `Shift ]));
      print_endline
        (Monitor_state.Tab.label (sample_lwd (Monitor_state.active_tab state)))
    done);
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
      (In_progress.to_progress
         { In_progress.default with
           complete = 3
         ; remaining = 1
         ; failed = 1
         ; running_jobs = 1
         ; goals = 1
         ; run = Some 1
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
    Monitor_state.add_trace_events state [ cache_event ~ts:100 "hit" "foo.cmi" ];
    printfn "=== Diagnostics tab ===";
    List.iter (sample ()) ~f:(printfn "%s");
    press renderer `Tab;
    printfn "=== Jobs tab (via Tab) ===";
    List.iter (sample ()) ~f:(printfn "%s");
    press renderer `Tab;
    printfn "=== Trace tab (via Tab) ===";
    List.iter (sample ()) ~f:(printfn "%s");
    press renderer `Tab;
    press_char renderer 'q';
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
    press_char renderer '?';
    let help_lines = sample () in
    printfn "help visible: %b" (has_text help_lines "Press 'q'");
    (* Pressing 'm' while help is open must dismiss help, NOT collapse diagnostics *)
    press_char renderer 'm';
    let after_m = sample () in
    printfn "help dismissed: %b" (not (has_text after_m "Press 'q'"));
    printfn "diagnostic still expanded: %b" (has_text after_m "First error");
    printfn "quit called: %b" !quit_called);
  List.iter
    [ 40, 12; 8, 3 ]
    ~f:(fun size ->
      with_view ~size (fun ~state:_ ~renderer ~sample ~quit_called:_ ->
        let before = sample () in
        press_char renderer '?';
        let opened = sample () in
        printfn
          "%dx%d opened: %b"
          (fst size)
          (snd size)
          (not (List.equal String.equal before opened));
        printfn
          "%dx%d key handled: %b"
          (fst size)
          (snd size)
          (Renderer.dispatch_key renderer (`ASCII 'x', []) = `Handled);
        let after_key = sample () in
        printfn
          "%dx%d restored after key: %b"
          (fst size)
          (snd size)
          (List.equal String.equal before after_key);
        press_char renderer '?';
        ignore (sample ());
        printfn
          "%dx%d click handled: %b"
          (fst size)
          (snd size)
          (Renderer.dispatch_mouse renderer (`Press `Left, (0, 0), []) = `Handled);
        let after_click = sample () in
        printfn
          "%dx%d restored after click: %b"
          (fst size)
          (snd size)
          (List.equal String.equal before after_click)));
  [%expect
    {|
    help visible: true
    help dismissed: true
    diagnostic still expanded: true
    quit called: false
    40x12 opened: true
    40x12 key handled: true
    40x12 restored after key: true
    40x12 click handled: true
    40x12 restored after click: true
    8x3 opened: true
    8x3 key handled: true
    8x3 restored after key: true
    8x3 click handled: true
    8x3 restored after click: true |}]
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
    click renderer (1, 3);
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
    press_char renderer '2';
    show_nonempty "empty jobs";
    press_char renderer '3';
    show_nonempty "empty trace";
    press_char renderer '1';
    ignore
      (Monitor_state.apply_diagnostics
         state
         [ Add (make_diag 1 "a-very-long-diagnostic-headline-that-should-truncate") ]);
    ignore (sample ());
    press_char renderer 'm';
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
    cache_event ~ts:i (if i mod 2 = 0 then "hit" else "miss") (Printf.sprintf "f%d.cmi" i)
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
                 In_progress.to_progress
                   { In_progress.default with
                     complete = next_int 50
                   ; remaining = next_int 50
                   ; failed = next_int 5
                   ; running_jobs = next_int 8
                   ; goals = 1
                   ; run = Some step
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
            press renderer k
          | 8 ->
            let { Dune_monitor.Drawing.Size.width = w; height = h } =
              Lwd.peek term_size
            in
            let x = if w = 0 then 0 else next_int w in
            let y = if h = 0 then 0 else next_int h in
            click renderer (x, y);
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
    click renderer (1, 3);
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
    let err : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 1 "Type error") with
        promotion = [ { in_build = "_build/default/foo.ml"; in_source = "foo.ml" } ]
      ; related = [ { message = Pp.verbatim "Defined here"; loc = make_loc "foo.ml" 1 } ]
      }
    in
    let warn : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 2 "Unused var") with severity = Some Warning }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add err; Add warn ]);
    printfn "=== initial ===";
    List.iter (sample ()) ~f:(printfn "%s");
    press_char renderer 'n';
    press renderer `Enter;
    let after_toggle = sample () in
    printfn
      "selected err collapsed: %b"
      (has_text after_toggle ">[+][1/2]" && not (has_text after_toggle "Defined here"));
    press_char renderer 'w';
    let after_w = sample () in
    printfn "warning hidden after w: %b" (not (has_text after_w "Unused var"));
    press_char renderer 'w';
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
    type_text renderer "npPftr";
    (* First X asks for confirmation; pressing z cancels it *)
    press_char renderer 'X';
    let prompt_lines = sample () in
    printfn "shutdown prompt visible: %b" (has_text prompt_lines "Press 'X' again");
    press_char renderer 'z';
    let cancel_lines = sample () in
    printfn "shutdown cancelled: %b" (has_text cancel_lines "Shutdown cancelled.");
    (* Double X enqueues Shutdown *)
    type_text renderer "XX";
    press renderer `Escape;
    let after_esc = sample () in
    printfn "toast cleared by Esc: %b" (not (has_text after_esc "Press 'X' again"));
    Lwt_main.run
      (let open Lwt.Syntax in
       let rec drain n acc =
         if n = 0
         then Lwt.return (List.rev acc)
         else
           let* a = Monitor_state.next_action state in
           drain (n - 1) (a :: acc)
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
    type_text renderer "/qux";
    let lines1 = sample () in
    printfn
      "diag filter 'qux': quit=%b has_d1=%b has_d2=%b has_bar=%b"
      !quit_called
      (has_text lines1 "Type mismatch")
      (has_text lines1 "Unbound value qux")
      (has_text lines1 "Filter: qux_");
    (* Confirm with Enter, then clear with Ctrl-U after re-opening and test case-insensitive *)
    press renderer `Enter;
    let lines_applied = sample () in
    printfn
      "diag applied bar: %b"
      (has_text lines_applied "Filter: qux  ('/' edit, Esc clear)");
    press_char renderer '/';
    ignore (Renderer.dispatch_key renderer (`ASCII 'u', [ `Ctrl ]));
    type_text renderer "MISx";
    press renderer `Backspace;
    press renderer `Enter;
    let lines2 = sample () in
    printfn
      "diag filter 'MIS': has_d1=%b has_d2=%b"
      (has_text lines2 "Type mismatch")
      (has_text lines2 "Unbound value qux");
    (* Escape clears active filter *)
    press renderer `Escape;
    let lines3 = sample () in
    printfn
      "diag after Esc: has_d1=%b has_d2=%b has_bar=%b"
      (has_text lines3 "Type mismatch")
      (has_text lines3 "Unbound value qux")
      (has_text lines3 "Filter:");
    (* Switch to Trace tab and filter events *)
    Monitor_state.add_trace_events
      state
      [ cache_event ~ts:10 "hit" "foo.cmi"; cache_event ~ts:10 "hit" "bar.cmi" ];
    press_char renderer '3';
    ignore (sample ());
    type_text renderer "/BAR";
    press renderer `Enter;
    let tlines1 = sample () in
    printfn
      "trace filter 'BAR': has_foo=%b has_bar=%b"
      (has_text tlines1 "foo.cmi")
      (has_text tlines1 "bar.cmi");
    press renderer `Escape;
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
    Monitor_state.add_trace_events
      state
      [ cache_event ~ts:10 "hit" unicode; cache_event ~ts:10 "hit" ascii ];
    List.iter [ '1'; '3' ] ~f:(fun tab ->
      press_char renderer tab;
      ignore (sample ());
      press_char renderer '/';
      type_utf_8 renderer "café/東京😀";
      ignore (Renderer.dispatch_key renderer (`Uchar (Uchar.of_int 0xe9), [ `Ctrl ]));
      let lines = sample () in
      printfn
        "%c editing: exact=%b unicode=%b ascii=%b"
        tab
        (has_text lines "Filter: café/東京😀_")
        (has_text lines unicode)
        (has_text lines ascii);
      press renderer `Enter;
      printfn
        "%c applied: exact=%b"
        tab
        (has_text (sample ()) "Filter: café/東京😀  ('/' edit, Esc clear)");
      press_char renderer '/';
      ignore (Renderer.dispatch_key renderer (`ASCII 'u', [ `Ctrl ]));
      type_utf_8 renderer "xé界😀";
      List.iter [ "xé界😀"; "xé界"; "xé"; "x"; ""; "" ] ~f:(fun query ->
        printfn
          "%c backspace: %S exact=%b"
          tab
          query
          (has_text (sample ()) ("Filter: " ^ query ^ "_"));
        press renderer `Backspace);
      press renderer `Escape;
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
    let ev_build = parse_trace_event (build_start_sexp ~ts:100 ~run_id:1 []) in
    let ev_proc =
      parse_trace_event (trace_sexp "process" "start" ~ts:200 [ kv "prog" "ocamlc" ])
    in
    let ev_warn =
      parse_trace_event (trace_sexp "file_watcher" "queue_overflow" ~ts:300 [])
    in
    Monitor_state.add_trace_events state [ ev_build; ev_proc ];
    let lines = sample () in
    printfn "cache n/a shown: %b" (has_text lines "Cache: n/a (DUNE_TRACE=+cache)");
    press_char renderer ' ';
    Monitor_state.add_trace_events state [ ev_warn ];
    let paused_lines = sample () in
    printfn "paused header +1: %b" (has_text paused_lines "[PAUSED +1]");
    printfn "warning banner shown: %b" (has_text paused_lines "File watcher warning");
    printfn
      "new event hidden while paused: %b"
      (not (has_text paused_lines "WARNING: queue_overflow"));
    press_char renderer ' ';
    let resumed_lines = sample () in
    printfn
      "new event visible after unpause: %b"
      (has_text resumed_lines "WARNING: queue_overflow");
    press_char renderer 'c';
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
  with_temp_dir ~prefix:"dune-monitor-diff" (fun dir ->
    let src = Filename.concat dir "expected.ml" in
    let dst = Filename.concat dir "actual.ml" in
    Io.String_path.write_file_exn src "let x = 1\nlet y = 2\nlet z = 3\n";
    Io.String_path.write_file_exn dst "let x = 1\nlet y = 42\nlet z = 3\n";
    with_view ~size:(96, 18) (fun ~state ~renderer ~sample ~quit_called:_ ->
      Monitor_state.set_connection state Connected;
      let err : Dune_rpc.Private.Diagnostic.t =
        { (make_diag 1 "Expect test diff") with
          promotion = [ { in_build = dst; in_source = src } ]
        }
      in
      ignore (Monitor_state.apply_diagnostics state [ Add err ]);
      ignore (sample ());
      press_char renderer 'n';
      press_char renderer 'd';
      let with_diff = sample () in
      printfn "diff shows removed: %b" (has_text with_diff "-let y = 2");
      printfn "diff shows added: %b" (has_text with_diff "+let y = 42");
      printfn "diff shows hunk: %b" (has_text with_diff "@@ ");
      press_char renderer 'd';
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
          (trace_sexp "file_watcher" "changed" ~ts:100 [ kv "path" "src/foo.ml" ])
      ; parse_trace_event (build_start_sexp ~ts:200 ~run_id:7 [ kv "restart" "false" ])
      ; parse_trace_event
          (trace_sexp
             "build"
             "build-restart"
             ~ts:300
             [ kv "run_id" "7"; kv_list "reasons" [ atom "src/bar.ml" ] ])
      ; parse_trace_event
          (build_finish_sexp
             ~ts:200
             ~dur_ns:2_000_000_000L
             ~run_id:7
             [ kv "outcome" "success"
             ; kv "restart_duration" "250000000"
             ; kv_list "process_times" [ kv "count" "12"; kv "elapsed_time" "6000000000" ]
             ; kv_list
                 "rules"
                 [ kv "discovered" "40"; kv "validated" "38"; kv "failed" "0" ]
             ; kv_list
                 "memo"
                 [ kv_list "restore" [ kv "nodes" "500" ]
                 ; kv_list "compute" [ kv "nodes" "42" ]
                 ]
             ])
      ]
    in
    Monitor_state.add_trace_events state events;
    ignore (sample ());
    press_char renderer '4';
    let summary_lines = sample () in
    printfn
      "has run #7 row: %b"
      (has_line_with
         summary_lines
         [ "#7"; "ok"; "2.00s"; "3.0x"; "38/40/0"; "src/foo.ml" ]);
    press renderer `Enter;
    let expanded = sample () in
    printfn
      "shows restart overhead: %b"
      (has_text expanded "Restarts: 1 (overhead 250.0ms)");
    printfn "shows reasons: %b" (has_text expanded "Reasons: src/bar.ml");
    printfn
      "shows memo breakdown: %b"
      (has_text expanded "Memo: 42 computed, 500 restored");
    press renderer `Enter;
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

let build_finish run dur_ns fields =
  parse_trace_event (build_finish_sexp ~ts:100 ~dur_ns ~run_id:run fields)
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
      [ build_finish 2 100L []; build_finish 12 100L []; build_finish 1 100L [] ];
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
    Monitor_state.add_trace_events state [ build_finish 13 200L [] ];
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
      [ build_finish 3 100L []; build_finish 1 100L []; build_finish 2 100L [] ];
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
    Monitor_state.add_trace_events state [ build_finish 4 100L [] ];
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

let%expect_test "Builds selection and details with reused and evicted run IDs" =
  with_view ~size:(96, 16) (fun ~state ~renderer ~sample ~quit_called:_ ->
    let finish id count =
      build_finish
        id
        1000L
        [ kv_list "process_times" [ kv "count" (Int.to_string count) ] ]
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
  let size height = Dune_monitor.Drawing.Size.of_pair (48, height) in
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
      [ finish 12 3_000_000_000L
      ; finish 1 3_000_000_000L
      ; finish 2 200_000_000L
      ; finish 3 900_000_000L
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
    Monitor_state.add_trace_events state [ finish 4 500_000_000L ];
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
          10L
          [ field "outcome" "success"
          ; rules [ field "validated" "5"; field "failed" "1" ]
          ; rss "-1"
          ]
      ; changed "a b"
      ; build_finish
          2
          10L
          [ rules [ field "validated" "5"; field "discovered" "12"; field "failed" "0" ]
          ; elapsed "0"
          ; rss "0"
          ]
      ; build_finish
          3
          10L
          [ field "outcome" "okay-and-wider"
          ; rules [ field "validated" "3"; field "discovered" "8"; field "failed" "0" ]
          ; elapsed "20"
          ; rss "2000"
          ]
      ; build_finish 4 10L [ rules [ field "validated" "9" ]; elapsed "30"; rss "1000" ]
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
    press_char renderer 'N';
    let after_prev = sample () in
    printfn "after N shows item 9: %b" (has_text after_prev "diagnostic_item_9");
    (* Pressing n wraps back to item 0 and scrolls back up *)
    press_char renderer 'n';
    let after_next = sample () in
    printfn "after n shows item 0: %b" (has_text after_next "diagnostic_item_0");
    (* Trace promote/promote event marks diagnostic 0 as [PROMOTED] *)
    Monitor_state.add_trace_events state [ promote_event ~ts:100 ~how:None "src/a.ml" ];
    let after_promo = sample () in
    printfn "after promote shows PROMOTED: %b" (has_text after_promo "[PROMOTED]");
    (* Next build_start clears promoted state *)
    Monitor_state.add_trace_events
      state
      [ parse_trace_event (build_start_sexp ~ts:200 ~run_id:2 []) ];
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
    press_char renderer 'W';
    let modal_lines = sample () in
    printfn "modal shows Workspaces title: %b" (has_text modal_lines "Workspaces");
    printfn
      "modal marks alpha active: %b"
      (has_text modal_lines "/ws/alpha (pid 1001) [active]");
    (* q closes modal without quitting monitor *)
    press_char renderer 'q';
    let closed_lines = sample () in
    printfn
      "q closed modal without quitting: quit=%b title_visible=%b"
      !quit_called
      (has_text closed_lines "Workspaces");
    (* Re-open, move down to beta, press Enter to request switch *)
    press_char renderer 'W';
    ignore (sample ());
    press_char renderer 'j';
    ignore (sample ());
    press renderer `Enter;
    let chosen = Lwt_main.run (Monitor_state.next_workspace_switch state) in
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
  let show_cmd label editor loc =
    match Editor.target_of_loc ~workspace_root:ws loc with
    | None -> printfn "%s: no target" label
    | Some target ->
      (match Editor.build_command ~editor target with
       | None -> printfn "%s: no cmd" label
       | Some { prog; args } ->
         printfn "%s: %s [%s]" label prog (String.concat ~sep:", " args))
  in
  show_cmd "nvim relative" "nvim -u NONE" (make_loc "src/foo.ml" 42);
  show_cmd "code goto" "code -w" (make_loc "/abs/bar.ml" 7);
  show_cmd "hx colon" "hx" (make_loc "lib/baz.ml" 15);
  show_cmd "no line" "vim" (make_loc "src/foo.ml" 0);
  show_cmd "empty fname" "vim" (make_loc "" 5);
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let d_noloc = make_diag 1 "No loc error" in
    let d_loc : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 2 "Located error") with loc = Some (make_loc "src/main.ml" 19) }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add d_noloc; Add d_loc ]);
    ignore (sample ());
    (* Pressing o without selection shows error toast *)
    press_char renderer 'o';
    let lines1 = sample () in
    printfn "toast without selection: %b" (has_text lines1 "Select a diagnostic");
    (* Select d_noloc and press o -> no source location toast *)
    press_char renderer 'n';
    press_char renderer 'o';
    let lines2 = sample () in
    printfn "toast without loc: %b" (has_text lines2 "no source location");
    (* Select d_loc and press e -> queues loc *)
    press_char renderer 'n';
    press_char renderer 'e';
    let queued = Lwt_main.run (Monitor_state.next_open_loc state) in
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
        (In_progress.to_progress
           { In_progress.default with complete; remaining; goals = 1 })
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
          (In_progress.to_progress
             { In_progress.default with
               complete = checked
             ; remaining = discovered - checked
             ; goals = 1
             ; run = Some 0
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
        (trace_sexp "config" "init" ~ts:10 [ kv "version" "3.22.0"; kv "pid" "4321" ])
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
          (trace_sexp
             "process"
             "start"
             ~ts:100
             [ kv "pid" "5050"
             ; kv "prog" "ocamlopt"
             ; kv_list "target_files" [ atom "default/bar.cmx" ]
             ; kv "job_slots" "2"
             ; kv "queued" "15000000"
             ; kv_list "categories" [ atom "ocaml" ]
             ])
      ; parse_trace_event
          (trace_dur_sexp
             "process"
             "finish"
             ~ts:200
             ~dur_ns:2_500_000_000L
             [ kv "pid" "4040"
             ; kv "prog" "/usr/bin/ocamlopt"
             ; kv_list "process_args" [ atom "-c"; atom "slow.ml" ]
             ; kv "dir" "_build/default"
             ; kv_list "target_files" [ atom "default/slow.cmx" ]
             ; kv "stderr" "warning 26: unused"
             ; kv_list "rusage" [ kv "user_cpu_time" "2100000000" ]
             ])
      ];
    ignore (sample ());
    press_char renderer '2';
    let lines = sample () in
    printfn
      "enriched live job shown: %b"
      (has_line_with
         lines
         [ "5050"; "target=default/bar.cmx"; "slots=2"; "queued=15.0ms" ]);
    printfn
      "slowest section shown: %b"
      (has_line_with lines [ "2.50s"; "ocamlopt -> default/slow.cmx" ]);
    press renderer `Enter;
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
    show "initial";
    Monitor_state.add_trace_events
      state
      [ promote_event ~ts:100 ~how:(Some "staged") "src/dune" ];
    show "after staged src/dune";
    Monitor_state.add_trace_events state [ promote_event ~ts:200 ~how:None "dune" ];
    show "after promoting root dune";
    Monitor_state.add_trace_events
      state
      [ promote_event ~ts:300 ~how:(Some "direct") "src/dune" ];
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
        (build_finish_sexp
           ~ts:200
           ~dur_ns:1_000_000_000L
           ~run_id:1
           [ kv "outcome" "bad\noutcome" ])
    in
    Monitor_state.add_trace_events state [ ev ];
    ignore (sample ());
    press_char renderer '4';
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
    press_char renderer 'X';
    ignore (sample ());
    press_char renderer 'j';
    let after_j = sample () in
    printfn "cancelled after j: %b" (has_text after_j "Shutdown cancelled.");
    press_char renderer 'X';
    ignore (sample ());
    let pending =
      try_next_action state |> Option.map ~f:show_action |> Option.value ~default:"none"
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
  with_temp_dir ~prefix:"dune-monitor-stale" (fun dir ->
    let src = Filename.concat dir "a.ml" in
    let dst = Filename.concat dir "a.ml.new" in
    Io.String_path.write_file_exn src "before\n";
    Io.String_path.write_file_exn dst "after\n";
    with_view ~size:(80, 16) (fun ~state ~renderer ~sample ~quit_called:_ ->
      Monitor_state.set_connection state Connected;
      let d1 : Dune_rpc.Private.Diagnostic.t =
        { (make_diag 1 "Diff error") with
          promotion = [ { in_build = dst; in_source = src } ]
        }
      in
      ignore (Monitor_state.apply_diagnostics state [ Add d1 ]);
      ignore (sample ());
      press_char renderer 'n';
      (* Collapse d1, then press d: diff preview should become visible *)
      press renderer `Enter;
      ignore (sample ());
      press_char renderer 'd';
      let after_d = sample () in
      printfn "diff visible on collapsed diag: %b" (has_text after_d "+after");
      (* Toggle diff preview off before removing d1 to avoid Lwd mutation warning *)
      press_char renderer 'd';
      ignore (sample ());
      (* Switch to Jobs tab, delete d1, then press p *)
      press_char renderer '2';
      ignore (sample ());
      ignore (Monitor_state.apply_diagnostics state [ Remove d1 ]);
      ignore (sample ());
      press_char renderer 'p';
      let p_action =
        try_next_action state |> Option.map ~f:show_action |> Option.value ~default:"none"
      in
      printfn "action after p on Jobs tab: %s" p_action;
      (* Return to Diagnostics with d1 gone; stale Enter must not be handled *)
      press_char renderer '1';
      ignore (sample ());
      printfn
        "stale Enter handled on Diagnostics: %b"
        (Renderer.dispatch_key renderer (`Enter, []) = `Handled);
      (* Builds tab: select run #1, reset_trace, add run #2, press Enter *)
      let mk_finish id = build_finish id 1_000_000_000L [ kv "outcome" "success" ] in
      Monitor_state.add_trace_events state [ mk_finish 1 ];
      press_char renderer '4';
      ignore (sample ());
      press_char renderer 'n';
      ignore (sample ());
      Monitor_state.reset_trace state;
      Monitor_state.add_trace_events state [ mk_finish 2 ];
      ignore (sample ());
      press renderer `Enter;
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
    press_char renderer 'W';
    ignore (sample ());
    type_text renderer "jjjj";
    ignore (sample ());
    (* Shrink from 5 to 2 workspaces; visual selection is index 1, pressing k should go to 0 *)
    Monitor_state.set_workspaces state [ mk_ws 0; mk_ws 1 ];
    ignore (sample ());
    press_char renderer 'k';
    ignore (sample ());
    press renderer `Enter;
    ignore (sample ());
    let chosen = Lwt_main.run (Monitor_state.next_workspace_switch state) in
    printfn "chosen after shrink+k: %s" (Path.External.to_string chosen.root);
    (* Open Workspace_switcher and click [?] button at (1, 0) *)
    press_char renderer 'W';
    ignore (sample ());
    click renderer (1, 0);
    let after_click = sample () in
    printfn "help opened over switcher: %b" (has_text after_click "Press 'q'");
    (* Dismiss help if opened, then press q: switcher should close without quitting *)
    press_char renderer 'x';
    let after_x = sample () in
    printfn
      "after x: help=%b switcher=%b"
      (has_text after_x "Press 'q'")
      (has_text after_x "Workspaces");
    press_char renderer 'q';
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
    press_char renderer 'l';
    let diag_lines = sample () in
    printfn
      "diagnostics shifted horizontally on l: %b"
      (not (has_text diag_lines "[-][1/5]"));
    let jobs =
      List.init 10 ~f:(fun i ->
        Dune_rpc.Private.Job.Event.Start
          { (make_job (i + 1) (100 + i) (Printf.sprintf "cmd %d" i)) with
            started_at = float_of_int i
          })
    in
    Monitor_state.apply_jobs state jobs;
    press_char renderer '2';
    ignore (sample ());
    press_char renderer 'l';
    let job_lines = sample () in
    printfn "jobs shifted horizontally on l: %b" (not (has_text job_lines "PID"));
    let builds =
      List.init 10 ~f:(fun i ->
        build_finish (i + 1) 1_000_000_000L [ kv "outcome" "success" ])
    in
    Monitor_state.add_trace_events state builds;
    press_char renderer '4';
    ignore (sample ());
    press_char renderer 'l';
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
  with_temp_dir ~prefix:"dune-monitor-pdiff" (fun dir ->
    let path name = Filename.concat dir name in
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
    Io.String_path.write_file_exn f_nl "foo\n";
    Io.String_path.write_file_exn f_nonl "foo";
    Io.String_path.write_file_exn f_crlf "foo\r\n";
    Io.String_path.write_file_exn f_empty "";
    Io.String_path.write_file_exn f_old "a\nold\nc\n";
    Io.String_path.write_file_exn f_new "a\nnew\nc\n";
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
    Monitor_state.add_trace_events state [ cache_event ~ts:100 "hit" "before_reset.cmi" ];
    ignore (sample ());
    press_char renderer ' ';
    ignore (sample ());
    Monitor_state.reset_trace state;
    Monitor_state.add_trace_events state [ cache_event ~ts:100 "hit" "after_reset.cmi" ];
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
  with_view ~size:(96, 20) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    Monitor_state.set_now state (Time.of_epoch_secs 110.0);
    Monitor_state.apply_jobs
      state
      [ Start { (make_job 1 5150 "ocamlopt -c a.ml") with started_at = 108.0 } ];
    let info =
      { sample_server_info with
        auto_promote = true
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
      (has_line_with jobs_lines [ "Running jobs (1/8)"; "[watch:eager]" ]);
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
    press_char renderer 'I';
    let modal_lines = sample () in
    let refresh_queued () =
      let p = Monitor_state.next_server_info_refresh state in
      match Lwt.state p with
      | Lwt.Return () -> true
      | Lwt.Sleep | Lwt.Fail _ ->
        Lwt.cancel p;
        false
    in
    printfn "opening modal queued refresh: %b" (refresh_queued ());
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
    press_char renderer 'r';
    printfn "r inside modal queued refresh: %b" (refresh_queued ());
    (* Pressing 'q' closes modal without quitting *)
    press_char renderer 'q';
    let after_q = sample () in
    printfn
      "q closed modal without quitting: quit=%b title_visible=%b"
      !quit_called
      (has_text after_q "Server Info");
    (* Re-open and dismiss with mouse click *)
    press_char renderer 'I';
    ignore (sample ());
    click renderer (10, 5);
    let after_click = sample () in
    printfn "mouse click dismissed modal: %b" (not (has_text after_click "Server Info"));
    (* When server_info is unavailable, modal explains cleanly *)
    Monitor_state.set_server_info state None;
    press_char renderer 'I';
    let unavail_lines = sample () in
    printfn
      "unavailable message shown: %b"
      (has_text unavail_lines "Server info unavailable");
    press renderer `Escape;
    ignore (sample ());
    (* Help screen documents 'I' info *)
    press_char renderer '?';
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
    let next_action_str () =
      try_next_action state |> Option.map ~f:show_action |> Option.value ~default:"none"
    in
    Monitor_state.set_connection state Connected;
    Monitor_state.set_progress state Success;
    ignore (sample ());
    (* Before concurrency is known (e.g. older server), pressing '+' shows toast *)
    press_char renderer '+';
    let lines_unavail = sample () in
    printfn
      "unavailable toast: %b"
      (has_text lines_unavail "Live concurrency control unavailable");
    Monitor_state.clear_toast state;
    Monitor_state.set_concurrency state (Some 2);
    Monitor_state.set_active_tab state Jobs;
    let jobs_lines = sample () in
    printfn "status has -j 2: %b" (has_text jobs_lines "[-j 2]");
    printfn "jobs header has -j 2: %b" (has_text jobs_lines "Jobs: 0 / -j 2");
    (* '+' increments to 3 *)
    press_char renderer '+';
    printfn "plus: %s" (next_action_str ());
    (* '-' decrements to 1 *)
    press_char renderer '-';
    printfn "minus from 2: %s" (next_action_str ());
    (* '-' at -j 1 clamps and sets info toast without queueing action *)
    Monitor_state.set_concurrency state (Some 1);
    press_char renderer '-';
    printfn "minus at 1 action: %s" (next_action_str ());
    let min_lines = sample () in
    printfn "min toast: %b" (has_text min_lines "minimum (-j 1)");
    (* Help screen documents concurrency controls *)
    press_char renderer '?';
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
    (* Help screen mentions 'b' build *)
    press_char renderer '?';
    let help_lines = sample () in
    printfn "help mentions b build: %b" (has_text help_lines "'b' build");
    press renderer `Escape;
    ignore (sample ());
    (* Typing 'b' while filter bar is editing does not open Build Targets *)
    press_char renderer '/';
    ignore (sample ());
    press_char renderer 'b';
    let filter_lines = sample () in
    printfn "filter captures b: %b" (not (has_text filter_lines "Build Targets"));
    press renderer `Escape;
    ignore (sample ());
    (* Press b to open Build Targets modal *)
    press_char renderer 'b';
    let modal_lines = sample () in
    printfn "modal visible: %b" (has_text modal_lines "Build Targets");
    (* Mouse click does not leak to tab bar behind modal *)
    click renderer (25, 1);
    ignore (sample ());
    printfn
      "tab unchanged on click: %b"
      (Monitor_state.Tab.equal (sample_lwd (Monitor_state.active_tab state)) Diagnostics);
    (* Enter on empty input keeps modal open *)
    press renderer `Enter;
    let still_open = sample () in
    printfn "empty enter keeps modal open: %b" (has_text still_open "Build Targets");
    (* Typing 'q' does not quit; Backspace and Ctrl-U edit input; Esc cancels *)
    type_text renderer "qux";
    press renderer `Backspace;
    let after_bs = sample () in
    printfn
      "typed q without quit and backspaced: quit=%b has_qu=%b"
      !quit_called
      (has_text after_bs "Target(s): qu_");
    ignore (Renderer.dispatch_key renderer (`ASCII 'u', [ `Ctrl ]));
    let after_ctrl_u = sample () in
    printfn "ctrl-u cleared input: %b" (has_text after_ctrl_u "Target(s): _");
    press renderer `Escape;
    let after_esc = sample () in
    printfn "esc closed modal: %b" (not (has_text after_esc "Build Targets"));
    (* Re-open, cycle presets with Tab, submit @check *)
    press_char renderer 'b';
    ignore (sample ());
    press renderer `Tab;
    let after_tab = sample () in
    printfn "tab selected @check: %b" (has_text after_tab "Target(s): @check_");
    press renderer `Enter;
    ignore (sample ());
    (* Re-open, type multiple targets, submit *)
    press_char renderer 'b';
    ignore (sample ());
    type_text renderer "  @all   bin/main.exe  ";
    press renderer `Enter;
    let after_submit = sample () in
    printfn "submit closed modal: %b" (not (has_text after_submit "Build Targets"));
    let show = function
      | Monitor_state.Action.Build_targets ts -> String.concat ~sep:", " ts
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
    ignore (sample ());
    press_char renderer 'b';
    ignore (sample ());
    let targets = [ "lib/café/東京😀.exe"; "src/café.ml"; "@check" ] in
    let text = String.concat ~sep:" " targets in
    type_utf_8 renderer text;
    ignore (Renderer.dispatch_key renderer (`Uchar (Uchar.of_int 0xe9), [ `Ctrl ]));
    printfn "prompt exact: %b" (has_text (sample ()) ("Target(s): " ^ text ^ "_"));
    press renderer `Enter;
    (match try_next_action state with
     | Some (Build_targets actual) ->
       printfn "queued: %s" (String.concat ~sep:", " actual);
       printfn "round-trip exact: %b" (List.equal String.equal targets actual)
     | _ -> print_endline "no build targets queued");
    ignore (sample ());
    press_char renderer 'b';
    ignore (sample ());
    press renderer `Tab;
    type_utf_8 renderer "é";
    press renderer (`Arrow `Down);
    printfn
      "typing clears preset selection: %b"
      (has_text (sample ()) "Target(s): @check_");
    ignore (Renderer.dispatch_key renderer (`ASCII 'u', [ `Ctrl ]));
    type_utf_8 renderer "bin/xé界😀";
    List.iter
      [ "bin/xé界😀"; "bin/xé界"; "bin/xé"; "bin/x"; "bin/"; "bin"; "bi"; "b"; ""; "" ]
      ~f:(fun text ->
        printfn
          "backspace: %S exact=%b"
          text
          (has_text (sample ()) ("Target(s): " ^ text ^ "_"));
        press renderer `Backspace);
    press renderer `Escape;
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

let%expect_test "jobs tab Enter recovers from stale selected_id after eviction or reset" =
  with_view ~size:(96, 18) (fun ~state ~renderer ~sample ~quit_called:_ ->
    Monitor_state.set_connection state Connected;
    let mk_proc ~dur_ns name =
      parse_trace_event
        (trace_dur_sexp
           "process"
           "finish"
           ~ts:100
           ~dur_ns
           [ kv "prog" "/usr/bin/ocamlopt"
           ; kv_list "process_args" [ atom "-c"; atom name ]
           ])
    in
    (* Select an initial slow action in the Jobs tab *)
    Monitor_state.add_trace_events state [ mk_proc ~dur_ns:1_000_000_000L "evicted.ml" ];
    ignore (sample ());
    press_char renderer '2';
    ignore (sample ());
    press_char renderer 'n';
    ignore (sample ());
    (* Evict the selected action by inserting 25 slower actions *)
    let slower =
      List.init 25 ~f:(fun i ->
        let idx = i + 1 in
        mk_proc
          ~dur_ns:(Int64.mul (Int64.of_int (idx + 2)) 1_000_000_000L)
          (Printf.sprintf "action_%d.ml" idx))
    in
    Monitor_state.add_trace_events state slower;
    ignore (sample ());
    press renderer `Enter;
    let after_evict = sample () in
    printfn
      "first action expanded after eviction: %b"
      (has_text after_evict "Command: /usr/bin/ocamlopt -c action_25.ml");
    (* Reset trace so slowest_actions is empty; Enter must not be handled *)
    Monitor_state.reset_trace state;
    ignore (sample ());
    printfn
      "stale Enter handled when empty: %b"
      (Renderer.dispatch_key renderer (`Enter, []) = `Handled);
    (* Add a fresh slow action after reset_trace; Enter must expand it *)
    Monitor_state.add_trace_events state [ mk_proc ~dur_ns:2_000_000_000L "fresh.ml" ];
    ignore (sample ());
    press renderer `Enter;
    let after_reset = sample () in
    printfn
      "first action expanded after reset: %b"
      (has_text after_reset "Command: /usr/bin/ocamlopt -c fresh.ml"));
  [%expect
    {|
    first action expanded after eviction: true
    stale Enter handled when empty: false
    first action expanded after reset: true |}]
;;

let try_next_copy state =
  let p = Monitor_state.next_copy state in
  match Lwt.state p with
  | Lwt.Return s -> Some s
  | Lwt.Sleep ->
    Lwt.cancel p;
    None
  | Lwt.Fail exn -> raise exn
;;

let%expect_test "y and Y copy diagnostic text and location via clipboard" =
  with_view ~size:(96, 18) (fun ~state ~renderer ~sample ~quit_called:_ ->
    let next_copy_str () = try_next_copy state |> Option.value ~default:"<none>" in
    Monitor_state.set_connection state Connected;
    let d_noloc = make_diag 1 "  No loc error\n  second line  \n" in
    let d_blank : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 2 "Blank fname") with loc = Some (make_loc "   " 5) }
    in
    let loc_with_col : Lexbuf.Loc.t =
      let pos =
        { Lexing.pos_fname = "src/main.ml"; pos_lnum = 12; pos_bol = 10; pos_cnum = 13 }
      in
      { Lexbuf.Loc.start = pos; stop = pos }
    in
    let d_loc : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 3 "Type mismatch\nexpected int") with loc = Some loc_with_col }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add d_noloc; Add d_blank; Add d_loc ]);
    ignore (sample ());
    (* Unselected: y and Y show error toast and queue nothing *)
    press_char renderer 'y';
    printfn
      "unselected y toast=%b copy=%s"
      (has_text (sample ()) "Select a diagnostic with 'n' first to copy.")
      (next_copy_str ());
    Monitor_state.clear_toast state;
    ignore (sample ());
    press_char renderer 'Y';
    printfn
      "unselected Y toast=%b copy=%s"
      (has_text (sample ()) "Select a diagnostic with 'n' first to copy.")
      (next_copy_str ());
    Monitor_state.clear_toast state;
    (* Select d_noloc *)
    press_char renderer 'n';
    ignore (sample ());
    (* Ctrl/Meta modifiers do not trigger copy *)
    ignore (Renderer.dispatch_key renderer (`ASCII 'y', [ `Ctrl ]));
    ignore (Renderer.dispatch_key renderer (`ASCII 'Y', [ `Meta ]));
    printfn "ctrl/meta ignored copy=%s" (next_copy_str ());
    (* y copies trimmed plain text *)
    press_char renderer 'y';
    printfn
      "d_noloc y toast=%b copy=%S"
      (has_text (sample ()) "Copied diagnostic to clipboard.")
      (next_copy_str ());
    (* Y on loc-less diagnostic shows error toast *)
    press_char renderer 'Y';
    printfn
      "d_noloc Y toast=%b copy=%s"
      (has_text (sample ()) "Selected diagnostic has no source location.")
      (next_copy_str ());
    (* Select d_blank (whitespace filename) -> Y also shows no source location *)
    press_char renderer 'n';
    ignore (sample ());
    press_char renderer 'Y';
    printfn
      "d_blank Y toast=%b copy=%s"
      (has_text (sample ()) "Selected diagnostic has no source location.")
      (next_copy_str ());
    (* Select d_loc -> y copies text, Y (including Shift) copies file:line:col *)
    press_char renderer 'n';
    ignore (sample ());
    press_char renderer 'y';
    printfn
      "d_loc y toast=%b copy=%S"
      (has_text (sample ()) "Copied diagnostic to clipboard.")
      (next_copy_str ());
    ignore (Renderer.dispatch_key renderer (`ASCII 'Y', [ `Shift ]));
    printfn
      "d_loc Y toast=%b copy=%s"
      (has_text (sample ()) "Copied src/main.ml:12:4 to clipboard.")
      (next_copy_str ());
    (* Help screen documents 'y'/'Y' copy *)
    press_char renderer '?';
    let help_lines = sample () in
    printfn "help documents y/Y copy: %b" (has_text help_lines "'y'/'Y' copy"));
  [%expect
    {|
    unselected y toast=true copy=<none>
    unselected Y toast=true copy=<none>
    ctrl/meta ignored copy=<none>
    d_noloc y toast=true copy="No loc error\n  second line"
    d_noloc Y toast=true copy=<none>
    d_blank Y toast=true copy=<none>
    d_loc y toast=true copy="Type mismatch\nexpected int"
    d_loc Y toast=true copy=src/main.ml:12:4
    help documents y/Y copy: true |}]
;;

let%expect_test "Ctrl and Meta modifiers do not trigger plain key shortcuts" =
  with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called ->
    Monitor_state.set_connection state Connected;
    let diag : Dune_rpc.Private.Diagnostic.t =
      { (make_diag 1 "Sample error") with
        promotion = [ { in_build = "_build/default/foo.ml"; in_source = "foo.ml" } ]
      }
    in
    ignore (Monitor_state.apply_diagnostics state [ Add diag ]);
    ignore (sample ());
    let dispatch key = Renderer.dispatch_key renderer key in
    let active_tab () =
      Monitor_state.Tab.label (sample_lwd (Monitor_state.active_tab state))
    in
    let next_action_label () =
      match try_next_action state with
      | None -> "none"
      | Some a -> show_action a
    in
    ignore (dispatch (`ASCII 'n', [ `Ctrl ]));
    let after_ctrl_n = sample () in
    printfn "Ctrl-n selected diag: %b" (has_text after_ctrl_n ">[-][1/1]");
    press_char renderer 'n';
    ignore (sample ());
    ignore (dispatch (`ASCII 'p', [ `Meta ]));
    printfn "Meta-p enqueued action: %s" (next_action_label ());
    ignore (dispatch (`ASCII '2', [ `Ctrl ]));
    printfn "after Ctrl-2 tab: %s" (active_tab ());
    Monitor_state.set_active_tab state Diagnostics;
    ignore (sample ());
    ignore (dispatch (`Tab, [ `Ctrl ]));
    printfn "after Ctrl-Tab tab: %s" (active_tab ());
    Monitor_state.set_active_tab state Diagnostics;
    ignore (sample ());
    ignore (dispatch (`ASCII 'X', [ `Ctrl ]));
    printfn "Ctrl-X opened shutdown modal: %b" (has_text (sample ()) "Confirm Shutdown");
    press renderer `Escape;
    ignore (sample ());
    press_char renderer 'X';
    ignore (sample ());
    ignore (dispatch (`ASCII 'X', [ `Ctrl ]));
    printfn
      "Ctrl-X confirmed shutdown: %s (modal open: %b)"
      (next_action_label ())
      (has_text (sample ()) "Confirm Shutdown");
    press renderer `Escape;
    ignore (sample ());
    press_char renderer 'I';
    ignore (sample ());
    ignore (dispatch (`ASCII 'q', [ `Ctrl ]));
    printfn "Ctrl-q left Server Info open: %b" (has_text (sample ()) "Server Info");
    press renderer `Escape;
    ignore (sample ());
    ignore (dispatch (`ASCII 'q', [ `Ctrl ]));
    printfn "Ctrl-q triggered quit: %b" !quit_called;
    ignore (dispatch (`Tab, [ `Shift ]));
    printfn "after Shift-Tab tab: %s" (active_tab ());
    Monitor_state.set_active_tab state Diagnostics;
    ignore (sample ());
    type_text renderer "/abc";
    ignore (sample ());
    ignore (dispatch (`ASCII 'u', [ `Ctrl ]));
    printfn "Ctrl-U cleared filter: %b" (has_text (sample ()) "Filter: _"));
  [%expect
    {|
    Ctrl-n selected diag: false
    Meta-p enqueued action: none
    after Ctrl-2 tab: Diagnostics
    after Ctrl-Tab tab: Diagnostics
    Ctrl-X opened shutdown modal: false
    Ctrl-X confirmed shutdown: none (modal open: true)
    Ctrl-q left Server Info open: true
    Ctrl-q triggered quit: false
    after Shift-Tab tab: Builds
    Ctrl-U cleared filter: true
    |}]
;;

let%expect_test "Promo_diff.first_diff_line locates first differing line safely" =
  let module Promo_diff = Dune_monitor.Promo_diff in
  with_temp_dir ~prefix:"dune-monitor-first-diff" (fun dir ->
    let write name content =
      let p = Filename.concat dir name in
      Io.String_path.write_file_exn p content;
      p
    in
    let show label ~in_source ~in_build =
      let res =
        match Promo_diff.first_diff_line { in_source; in_build } with
        | None -> "none"
        | Some line -> Int.to_string line
      in
      printfn "%s: %s" label res
    in
    let base = write "base.ml" "l1\nl2\nl3\nl4\nl5\nl6\n" in
    let change4 = write "change4.ml" "l1\nl2\nl3\nCHANGED\nl5\nl6\n" in
    let insert3 = write "insert3.ml" "l1\nl2\nINSERTED\nl3\nl4\nl5\nl6\n" in
    let delete5 = write "delete5.ml" "l1\nl2\nl3\nl4\nl6\n" in
    let append = write "append.ml" "l1\nl2\nl3\nl4\nl5\nl6\nl7\n" in
    let same = write "same.ml" "l1\nl2\nl3\nl4\nl5\nl6\n" in
    let no_nl = write "no_nl.ml" "l1\nl2\nl3\nl4\nl5\nl6" in
    let binary = write "bin.dat" "l1\n\000binary\n" in
    let missing = Filename.concat dir "missing.ml" in
    show "change at line 4" ~in_source:base ~in_build:change4;
    show "insert at line 3" ~in_source:base ~in_build:insert3;
    show "delete at line 5" ~in_source:base ~in_build:delete5;
    show "append past eof" ~in_source:base ~in_build:append;
    show "identical" ~in_source:base ~in_build:same;
    show "trailing nl only" ~in_source:base ~in_build:no_nl;
    show "binary build" ~in_source:base ~in_build:binary;
    show "missing source" ~in_source:missing ~in_build:base;
    show "missing build" ~in_source:base ~in_build:missing);
  [%expect
    {|
    change at line 4: 4
    insert at line 3: 3
    delete at line 5: 5
    append past eof: 6
    identical: none
    trailing nl only: none
    binary build: none
    missing source: none
    missing build: 1 |}]
;;

let%expect_test "pressing o on promotable diagnostic jumps to first diff line when at 1:0"
  =
  with_temp_dir ~prefix:"dune-monitor-open-promo" (fun dir ->
    let src = Filename.concat dir "test.t" in
    let dst = Filename.concat dir "test.t.corrected" in
    Io.String_path.write_file_exn src "a\nb\nc\nold\ne\n";
    Io.String_path.write_file_exn dst "a\nb\nc\nnew\ne\n";
    let promo : Dune_rpc.Private.Diagnostic.Promotion.t =
      { in_source = src; in_build = dst }
    in
    with_view ~size:(80, 14) (fun ~state ~renderer ~sample ~quit_called:_ ->
      Monitor_state.set_connection state Connected;
      let explicit_pos =
        { Lexing.pos_fname = src; pos_lnum = 10; pos_bol = 100; pos_cnum = 102 }
      in
      let col_pos = { Lexing.pos_fname = src; pos_lnum = 1; pos_bol = 0; pos_cnum = 3 } in
      let d_default : Dune_rpc.Private.Diagnostic.t =
        { (make_diag 1 "Default loc promo") with
          loc = Some (make_loc src 1)
        ; promotion = [ promo ]
        }
      in
      let d_explicit : Dune_rpc.Private.Diagnostic.t =
        { (make_diag 2 "Explicit loc promo") with
          loc = Some { Lexbuf.Loc.start = explicit_pos; stop = explicit_pos }
        ; promotion = [ promo ]
        }
      in
      let d_col : Dune_rpc.Private.Diagnostic.t =
        { (make_diag 3 "Explicit col promo") with
          loc = Some { Lexbuf.Loc.start = col_pos; stop = col_pos }
        ; promotion = [ promo ]
        }
      in
      ignore
        (Monitor_state.apply_diagnostics
           state
           [ Add d_default; Add d_explicit; Add d_col ]);
      ignore (sample ());
      let open_next label =
        press_char renderer 'n';
        press_char renderer 'o';
        let loc = Lwt_main.run (Monitor_state.next_open_loc state) in
        printfn
          "%s: line=%d col=%d"
          label
          loc.start.pos_lnum
          (loc.start.pos_cnum - loc.start.pos_bol)
      in
      open_next "default 1:0";
      open_next "explicit 10:2";
      open_next "explicit 1:3"));
  [%expect
    {|
    default 1:0: line=4 col=0
    explicit 10:2: line=10 col=2
    explicit 1:3: line=1 col=3 |}]
;;
