open Stdune
module Dune_rpc = Dune_rpc.Private

let () =
  Stdune.Path.set_root (Stdune.Path.External.of_filename_relative_to_initial_cwd ".");
  Stdune.Path.Build.set_build_dir (Stdune.Path.Outside_build_dir.of_string "_build")
;;

let test ~dir ~f main =
  let description = `Diagnostic (Dune_rpc.Compound_user_error.make ~main ~related:[]) in
  Console.printf "---- Original ----";
  f main;
  Console.printf "------- RPC ------";
  Dune_engine.Build_system_error.For_tests.make ~description ~dir ~promotion:None ()
  |> Dune_rpc_impl.Diagnostics.For_tests.diagnostic_of_error
  |> Dune_rpc.Diagnostic.to_user_message
  |> f
;;

let test_plain ~dir main = test main ~dir ~f:Console.print_user_message

let test_dyn ~dir main =
  test main ~dir ~f:(fun x ->
    Stdune.User_message.pp x
    |> Pp.to_dyn Stdune.User_message.Style.to_dyn
    |> Dyn.to_string
    |> print_endline)
;;

let scrub output =
  Re.replace_string
    (Re.compile (Re.str Stdune.Path.(to_absolute_filename root)))
    ~by:"TEST"
    output
  |> print_endline
;;

let%expect_test "serialize and deserialize error message" =
  let dir = None in
  let message = User_error.make [ Pp.verbatim "Oh no!" ] in
  test_plain ~dir message;
  test_dyn ~dir message;
  [%expect
    {|
    ---- Original ----
    Error: Oh no!
    ------- RPC ------
    Error: Oh no!
    ---- Original ----
    Vbox
      (0,
       Seq
         (Box
            (0,
             Concat
               (Break (("", 1, ""), ("", 0, "")),
                [ Seq (Tag (Error, Verbatim "Error"), Char ':')
                ; Verbatim "Oh no!"
                ])),
          Break (("", 0, ""), ("", 0, ""))))
    ------- RPC ------
    Vbox
      (0,
       Seq
         (Box
            (0,
             Vbox
               (0,
                Box
                  (0,
                   Concat
                     (Break (("", 1, ""), ("", 0, "")),
                      [ Seq (Tag (Error, Verbatim "Error"), Char ':')
                      ; Verbatim "Oh no!"
                      ])))),
          Break (("", 0, ""), ("", 0, ""))))
    |}]
;;

let%expect_test "For_handlers.source_path_of_string checks workspace path boundary" =
  let root =
    Stdune.Path.to_absolute_filename (Stdune.Path.source Stdune.Path.Source.root)
  in
  List.iter
    [ root, "root"
    ; root ^ "/sub/foo.ml", "in-workspace"
    ; root ^ "2/foo.ml", "sibling-prefix"
    ]
    ~f:(fun (path, label) ->
      let res =
        match Dune_rpc_impl.For_handlers.source_path_of_string path with
        | p -> "Ok " ^ Stdune.Path.Source.to_string p
        | exception User_error.E _ -> "User_error"
      in
      printfn "%s: %s" label res);
  [%expect
    {|
    root: Ok .
    in-workspace: Ok sub/foo.ml
    sibling-prefix: User_error |}]
;;

let%expect_test "serialize and deserialize error message with location" =
  let loc = Stdune.Loc.of_pos ("Bar", 1, 2, 3) in
  let dir = Some (Stdune.Path.of_string "/Foo") in
  let message = User_error.make ~loc [ Pp.verbatim "An error with location!" ] in
  test_plain ~dir message;
  test_dyn ~dir message;
  scrub [%expect.output];
  [%expect
    {|
    ---- Original ----
    File "Bar", line 1, characters 2-3:
    Error: An error with location!
    ------- RPC ------
    File "TEST/Bar", line 1, characters 2-3:
    Error: An error with location!
    ---- Original ----
    Vbox
      (0,
       Concat
         (Nop,
          [ Seq
              (Box (0, Tag (Loc, Text "File \"Bar\", line 1, characters 2-3:")),
               Break (("", 0, ""), ("", 0, "")))
          ; Seq
              (Box
                 (0,
                  Concat
                    (Break (("", 1, ""), ("", 0, "")),
                     [ Seq (Tag (Error, Verbatim "Error"), Char ':')
                     ; Verbatim "An error with location!"
                     ])),
               Break (("", 0, ""), ("", 0, "")))
          ]))
    ------- RPC ------
    Vbox
      (0,
       Concat
         (Nop,
          [ Seq
              (Box
                 (0,
                  Tag
                    (Loc,
                     Text
                       "File \"TEST/Bar\", line 1, characters 2-3:")),
               Break (("", 0, ""), ("", 0, "")))
          ; Seq
              (Box
                 (0,
                  Vbox
                    (0,
                     Box
                       (0,
                        Concat
                          (Break (("", 1, ""), ("", 0, "")),
                           [ Seq (Tag (Error, Verbatim "Error"), Char ':')
                           ; Verbatim "An error with location!"
                           ])))),
               Break (("", 0, ""), ("", 0, "")))
          ]))
    |}]
;;

let%expect_test "serialize and deserialize error with location excerpt and hint" =
  Io.String_path.write_file_exn "foo.ml" "let x = 1\nlet y = 2\nlet z = 3\n";
  let loc = Stdune.Loc.of_pos ("foo.ml", 1, 2, 3) in
  let dir = Some (Stdune.Path.of_string ".") in
  let hints = [ Pp.verbatim "Hint 1"; Pp.verbatim "Hint 2" ] in
  let message = User_error.make ~loc ~hints [ Pp.verbatim "An error with location!" ] in
  test_plain ~dir message;
  test_dyn ~dir message;
  scrub [%expect.output];
  [%expect
    {|
    ---- Original ----
    File "foo.ml", line 1, characters 2-3:
    1 | let x = 1
          ^
    Error: An error with location!
    Hint: Hint 1
    Hint: Hint 2
    ------- RPC ------
    File "TEST/foo.ml", line 1, characters 2-3:
    1 | let x = 1
          ^
    Error: An error with location!
    Hint: Hint 1
    Hint: Hint 2
    ---- Original ----
    Vbox
      (0,
       Concat
         (Nop,
          [ Seq
              (Box
                 (0, Tag (Loc, Text "File \"foo.ml\", line 1, characters 2-3:")),
               Break (("", 0, ""), ("", 0, "")))
          ; Seq
              (Box
                 (0,
                  Concat
                    (Break (("", 1, ""), ("", 0, "")),
                     [ Seq (Tag (Error, Verbatim "Error"), Char ':')
                     ; Verbatim "An error with location!"
                     ])),
               Break (("", 0, ""), ("", 0, "")))
          ; Seq
              (Box
                 (0,
                  Seq
                    (Seq
                       (Tag (Hint, Verbatim "Hint:"),
                        Break (("", 1, ""), ("", 0, ""))),
                     Verbatim "Hint 1")),
               Break (("", 0, ""), ("", 0, "")))
          ; Seq
              (Box
                 (0,
                  Seq
                    (Seq
                       (Tag (Hint, Verbatim "Hint:"),
                        Break (("", 1, ""), ("", 0, ""))),
                     Verbatim "Hint 2")),
               Break (("", 0, ""), ("", 0, "")))
          ]))
    ------- RPC ------
    Vbox
      (0,
       Concat
         (Nop,
          [ Seq
              (Box
                 (0,
                  Tag
                    (Loc,
                     Text
                       "File \"TEST/foo.ml\", line 1, characters 2-3:")),
               Break (("", 0, ""), ("", 0, "")))
          ; Seq
              (Box
                 (0,
                  Vbox
                    (0,
                     Concat
                       (Break (("", 0, ""), ("", 0, "")),
                        [ Box
                            (0,
                             Concat
                               (Break (("", 1, ""), ("", 0, "")),
                                [ Seq (Tag (Error, Verbatim "Error"), Char ':')
                                ; Verbatim "An error with location!"
                                ]))
                        ; Box
                            (0,
                             Seq
                               (Seq
                                  (Tag (Hint, Verbatim "Hint:"),
                                   Break (("", 1, ""), ("", 0, ""))),
                                Verbatim "Hint 1"))
                        ; Box
                            (0,
                             Seq
                               (Seq
                                  (Tag (Hint, Verbatim "Hint:"),
                                   Break (("", 1, ""), ("", 0, ""))),
                                Verbatim "Hint 2"))
                        ]))),
               Break (("", 0, ""), ("", 0, "")))
          ]))
    |}]
;;

let scrub_parent output =
  let root = Stdune.Path.(to_absolute_filename root) in
  let parent = Filename.dirname root in
  output
  |> Re.replace_string (Re.compile (Re.str root)) ~by:"TEST"
  |> Re.replace_string (Re.compile (Re.str parent)) ~by:"PARENT"
  |> print_endline
;;

let print_diagnostic_loc ~dir loc =
  let main = User_error.make ~loc [ Pp.verbatim "boom" ] in
  let description = `Diagnostic (Dune_rpc.Compound_user_error.make ~main ~related:[]) in
  let err =
    Dune_engine.Build_system_error.For_tests.make ~description ~dir ~promotion:None ()
  in
  let diag = Dune_rpc_impl.Diagnostics.For_tests.diagnostic_of_error err in
  match Dune_rpc.Diagnostic.loc diag with
  | None -> print_endline "None"
  | Some { start; _ } -> printfn "Some %s" start.pos_fname
;;

let%expect_test "diagnostic location in subdirectory" =
  let dir = Some (Stdune.Path.of_string "sub") in
  let loc = Stdune.Loc.of_pos ("sub/dune", 1, 0, 5) in
  print_diagnostic_loc ~dir loc;
  scrub [%expect.output];
  [%expect {| Some TEST/sub/dune |}]
;;

let%expect_test "diagnostic location with .. prefix" =
  let dir = Some (Stdune.Path.of_string ".") in
  let loc = Stdune.Loc.of_pos ("../foo.ml", 1, 0, 5) in
  (try print_diagnostic_loc ~dir loc with
   | exn -> printfn "raised: %s" (Printexc.to_string exn));
  scrub_parent [%expect.output];
  [%expect {| Some TEST/../foo.ml |}]
;;

let%expect_test "diagnostic location with Loc.none" =
  let dir = Some (Stdune.Path.of_string ".") in
  print_diagnostic_loc ~dir Stdune.Loc.none;
  scrub [%expect.output];
  [%expect {| None |}]
;;

let%expect_test "User_error context, Loc.none, and memo stack over RPC" =
  let capture f =
    match
      Fiber.run
        (Fiber.collect_errors (fun () -> Memo.run (f ())))
        ~iter:(fun () -> Code_error.raise "unexpected suspension" [])
    with
    | Ok () -> Code_error.raise "expected failure" []
    | Error exns -> exns
  in
  let print_exns exns =
    List.iter exns ~f:(fun exn ->
      Dune_engine.Build_system_error.of_exn exn
      |> List.iter ~f:(fun err ->
        Dune_rpc_impl.Diagnostics.For_tests.diagnostic_of_error err
        |> Dune_rpc.Diagnostic.to_user_message
        |> Console.print_user_message))
  in
  print_endline "--- alt context with Loc.none and memo stack ---";
  capture (fun () ->
    Memo.push_stack_frame
      ~human_readable_description:(fun () -> Pp.text "target foo")
      (fun () ->
         raise
           (User_error.E
              (User_message.make
                 ~prefix:User_error.prefix
                 ~dir:"_build/alt/sub"
                 ~loc:Loc.none
                 [ Pp.verbatim "Something failed" ]))))
  |> print_exns;
  print_endline "--- compound error in alt context with Loc.none ---";
  let compound =
    [ Dune_rpc.Compound_user_error.make
        ~main:(User_error.make ~loc:Loc.none [ Pp.verbatim "Compound failure" ])
        ~related:[]
    ]
  in
  print_exns
    [ Exn_with_backtrace.capture
        (User_error.E
           (User_message.make
              ~prefix:User_error.prefix
              ~dir:"_build/alt/sub"
              ~compound
              [ Pp.verbatim "Outer failure" ]))
    ];
  print_endline "--- default context suppresses Context header ---";
  print_exns
    [ Exn_with_backtrace.capture
        (User_error.E
           (User_message.make
              ~prefix:User_error.prefix
              ~dir:"_build/default/sub"
              [ Pp.verbatim "Default failure" ]))
    ];
  scrub [%expect.output];
  [%expect
    {|
    --- alt context with Loc.none and memo stack ---
    Context: alt
    Error: Something failed
    -> required by target foo
    --- compound error in alt context with Loc.none ---
    Context: alt
    Error: Compound failure
    --- default context suppresses Context header ---
    Error: Default failure
    |}]
;;

let%expect_test "related diagnostics preserve paragraphs and hints" =
  let loc = Stdune.Loc.of_pos ("foo.ml", 1, 0, 1) in
  let rel_loc = Stdune.Loc.of_pos ("bar.ml", 2, 0, 3) in
  let main = User_error.make ~loc [ Pp.verbatim "Main error" ] in
  let related =
    [ User_message.make
        ~loc:rel_loc
        ~hints:[ Pp.verbatim "Check bar.ml" ]
        [ Pp.verbatim "First paragraph."; Pp.verbatim "Second paragraph." ]
    ]
  in
  let description = `Diagnostic (Dune_rpc.Compound_user_error.make ~main ~related) in
  let diag =
    Dune_engine.Build_system_error.For_tests.make
      ~description
      ~dir:(Some (Stdune.Path.of_string "."))
      ~promotion:None
      ()
    |> Dune_rpc_impl.Diagnostics.For_tests.diagnostic_of_error
  in
  Console.print_user_message (Dune_rpc.Diagnostic.to_user_message diag);
  List.iter diag.related ~f:(fun { Dune_rpc.Diagnostic.Related.loc; message } ->
    Console.print_user_message
      (User_message.make ~loc:(Loc.of_lexbuf_loc loc) [ message ]));
  scrub [%expect.output];
  [%expect
    {|
    File "TEST/foo.ml", line 1, characters 0-1:
    1 | let x = 1
        ^
    Error: Main error
    File "TEST/bar.ml", line 2, characters 0-3:
    First paragraph.
    Second paragraph.
    Hint: Check bar.ml
    |}]
;;

let%expect_test "Server.stop cleans up TCP socket file and current debug ref" =
  let open Dune_scheduler in
  let rpc_debug_state () =
    match List.assoc (Debug.dump ()) "rpc" with
    | None -> "missing"
    | Some dyn -> Dyn.to_string dyn
  in
  let socket_file = Path.Build.to_string (Rpc.Where.rpc_socket_file ()) in
  let server =
    Dune_rpc_impl.Server.create
      ~registry:`Skip
      ~root:"."
      ~build:Disabled
      ~where:(`Ip (`Host "127.0.0.1", `Port 0))
      ~action_runner:None
      ~required:true
      No
  in
  printfn
    "before stop: socket_file=%b rpc=%s"
    (Fpath.exists socket_file)
    (rpc_debug_state ());
  let config =
    { Scheduler.Config.concurrency = 1
    ; print_ctrl_c_warning = false
    ; watch_exclusions = []
    }
  in
  Clflags.display := Quiet;
  Scheduler.Run.go config (fun () -> Dune_rpc_impl.Server.stop server);
  printfn
    "after stop: socket_file=%b rpc=%s"
    (Fpath.exists socket_file)
    (rpc_debug_state ());
  [%expect
    {|
    before stop: socket_file=true rpc={ connections = [] }
    after stop: socket_file=false rpc=None
    |}]
;;

let%expect_test "read_job_output tail, truncation, clamping, and missing files" =
  let run fiber = Fiber.run fiber ~iter:(fun () -> []) in
  let print_output label ~id ~max_bytes =
    let req =
      { Dune_rpc.Job_output.Request.id =
          Dune_rpc.Job.Id.create (Dune_engine.Running_jobs.Id.to_int id)
      ; max_bytes
      }
    in
    match Dune_rpc_impl.Server.For_tests.read_job_output req with
    | None -> printfn "%s: none" label
    | Some { stdout; stderr; stdout_truncated; stderr_truncated } ->
      printfn
        "%s: stdout=%S (trunc=%b) stderr=%S (trunc=%b)"
        label
        stdout
        stdout_truncated
        stderr
        stderr_truncated
  in
  let id = Dune_engine.Running_jobs.Id.gen () in
  print_output "not running" ~id ~max_bytes:1024;
  let stdout_path = Temp.create File ~prefix:"job_out_test" ~suffix:"stdout" in
  let stderr_path = Temp.create File ~prefix:"job_out_test" ~suffix:"stderr" in
  let missing_path = Path.of_string (Path.to_string stdout_path ^ ".does-not-exist") in
  Io.write_file_exn stdout_path "0123456789abcdef";
  Io.write_file_exn stderr_path "err-line\n";
  run
    (Dune_engine.Running_jobs.start
       id
       (Some (Pid.of_int_exn 42))
       ~description:(Pp.text "test job")
       ~started_at:(Time.of_ns 0)
       ~stdout_file:(Some stdout_path)
       ~stderr_file:(Some stderr_path));
  print_output "full" ~id ~max_bytes:1024;
  print_output "tail 6" ~id ~max_bytes:6;
  print_output "clamp min" ~id ~max_bytes:0;
  print_output "clamp neg" ~id ~max_bytes:(-5);
  run (Dune_engine.Running_jobs.stop id);
  print_output "after stop" ~id ~max_bytes:1024;
  let id2 = Dune_engine.Running_jobs.Id.gen () in
  run
    (Dune_engine.Running_jobs.start
       id2
       (Some (Pid.of_int_exn 43))
       ~description:(Pp.text "missing file job")
       ~started_at:(Time.of_ns 0)
       ~stdout_file:(Some missing_path)
       ~stderr_file:None);
  print_output "missing file" ~id:id2 ~max_bytes:1024;
  run (Dune_engine.Running_jobs.stop id2);
  Temp.destroy File stdout_path;
  Temp.destroy File stderr_path;
  [%expect
    {|
    not running: none
    full: stdout="0123456789abcdef" (trunc=false) stderr="err-line\n" (trunc=false)
    tail 6: stdout="abcdef" (trunc=true) stderr="-line\n" (trunc=true)
    clamp min: stdout="f" (trunc=true) stderr="\n" (trunc=true)
    clamp neg: stdout="f" (trunc=true) stderr="\n" (trunc=true)
    after stop: none
    missing file: stdout="" (trunc=false) stderr="" (trunc=false)
    |}]
;;
