open Stdune
open Fiber.O
module Client = Rpc.Client
open Dune_rpc_e2e
module Dune_rpc = Dune_rpc.Private
module Sub = Dune_rpc.Sub
module Diagnostic = Dune_rpc.Diagnostic
module Request = Dune_rpc.Public.Request
module Response = Dune_rpc.Response

let%expect_test "turn on and shutdown" =
  let test () =
    with_dune_watch (fun _pid ->
      run_client (fun client ->
        let+ () = dune_build client "." in
        printfn "shutting down"))
  in
  run test;
  [%expect
    {|
    Building .
    Build . succeeded
    shutting down |}]
;;

let%expect_test "server_info reports server config, contexts, and clients" =
  let test () =
    Io.String_path.write_file_exn
      "dune-workspace"
      "(lang dune 3.0)\n(profile release)\n(context default)\n";
    with_dune_watch
      ~watch_mode_args:
        [ "--passive-watch-mode"; "-j"; "3"; "--auto-promote"; "--stop-on-first-error" ]
      (fun _pid ->
         run_client (fun client ->
           let* req = Client.Versioned.prepare_request client Request.server_info in
           let req =
             match req with
             | Ok req -> req
             | Error e -> raise (Dune_rpc.Version_error.E e)
           in
           let+ res = Client.request client req () in
           match res with
           | Error e -> printfn "Error: %s" (Dyn.to_string (Response.Error.to_dyn e))
           | Ok info ->
             let watch_mode =
               match info.watch_mode with
               | `Eager -> "eager"
               | `Passive -> "passive"
               | `None -> "none"
             in
             let contexts =
               List.map
                 info.contexts
                 ~f:(fun { Dune_rpc.Server_info.Context.name; profile } ->
                   sprintf "%s(%s)" name profile)
               |> String.concat ~sep:", "
             in
             let clients = String.concat ~sep:", " info.clients in
             printfn "watch_mode=%s" watch_mode;
             printfn "concurrency=%d" info.concurrency;
             printfn "auto_promote=%b" info.auto_promote;
             printfn "stop_on_first_error=%b" info.stop_on_first_error;
             printfn "contexts=%s" contexts;
             printfn "clients=%s" clients))
  in
  run test;
  [%expect
    {|
    watch_mode=passive
    concurrency=3
    auto_promote=true
    stop_on_first_error=true
    contexts=default(release)
    clients=test |}]
;;

let files = List.iter ~f:(fun (f, contents) -> Io.String_path.write_file_exn f contents)

let on_diagnostic_event ids diagnostics =
  let cwd = Sys.getcwd () in
  let sanitize_path path =
    match String.drop_prefix path ~prefix:cwd with
    | None -> path
    | Some s -> "$CWD" ^ s
  in
  let sanitize_pp pp = Pp.verbatim (Format.asprintf "%a@." Pp.to_fmt pp) in
  let sanitize_loc =
    let sanitize_position (p : Lexing.position) =
      { p with pos_fname = sanitize_path p.pos_fname }
    in
    fun (loc : Lexbuf.Loc.t) ->
      Loc.of_lexbuf_loc loc |> Loc.map_pos ~f:sanitize_position |> Loc.to_lexbuf_loc
  in
  (* function to remove remove pp tags and hide junk from paths *)
  let map_event (d : Diagnostic.Event.t) f : Diagnostic.Event.t =
    match d with
    | Remove e -> Remove (f e)
    | Add e -> Add (f e)
  in
  let sanitize (d : Diagnostic.t) =
    let id =
      match
        List.find_map !ids ~f:(fun (original, normalized) ->
          if Ordering.is_eq (Diagnostic.Id.compare original d.id)
          then Some normalized
          else None)
      with
      | Some id -> id
      | None ->
        let id = Diagnostic.Id.create (List.length !ids) in
        ids := (d.id, id) :: !ids;
        id
    in
    let directory = Option.map d.directory ~f:sanitize_path in
    let promotion =
      List.map d.promotion ~f:(fun (p : Diagnostic.Promotion.t) ->
        let in_build = sanitize_path p.in_build in
        let in_source = sanitize_path p.in_source in
        { Diagnostic.Promotion.in_build; in_source })
    in
    let related =
      List.map d.related ~f:(fun (related : Diagnostic.Related.t) ->
        let loc = sanitize_loc related.loc in
        let message = sanitize_pp related.message in
        { Diagnostic.Related.message; loc })
    in
    { d with
      id
    ; message = sanitize_pp d.message
    ; loc = Option.map d.loc ~f:sanitize_loc
    ; directory
    ; promotion
    ; related
    }
  in
  if List.is_empty diagnostics
  then print_endline "<no diagnostics>"
  else
    List.iter diagnostics ~f:(fun (e : Diagnostic.Event.t) ->
      (match e with
       | Remove _ -> ()
       | Add e ->
         Diagnostic.promotion e
         |> List.iter ~f:(fun promotion ->
           let path = Diagnostic.Promotion.in_build promotion in
           if not (Sys.file_exists path)
           then printfn "FAILURE: promotion file %s does not exist" (sanitize_path path)));
      let e = map_event e sanitize in
      printfn "%s" (Dyn.to_string (Diagnostic.Event.to_dyn e)))
;;

let%expect_test "diagnostic event identifiers" =
  let diagnostic id message =
    { Diagnostic.id = Diagnostic.Id.create id
    ; message = Pp.text message
    ; targets = []
    ; loc = None
    ; severity = Some Error
    ; promotion = []
    ; directory = None
    ; related = []
    }
  in
  let first = diagnostic 41 "first" in
  let second = diagnostic 73 "second" in
  let ids = ref [] in
  on_diagnostic_event ids [ Add first; Add second ];
  on_diagnostic_event ids [ Remove first ];
  [%expect
    {|
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "message"; [ "Verbatim"; "first\n\
                                    " ] ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    [ "Add"
    ; [ [ "id"; "1" ]
      ; [ "message"; [ "Verbatim"; "second\n\
                                    " ] ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    [ "Remove"
    ; [ [ "id"; "0" ]
      ; [ "message"; [ "Verbatim"; "first\n\
                                    " ] ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}];
  on_diagnostic_event (ref []) [ Add second ];
  [%expect
    {|
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "message"; [ "Verbatim"; "second\n\
                                    " ] ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let setup_diagnostics f =
  let exec _pid =
    run_client (fun client ->
      (* First we test for regular errors *)
      files [ "dune-project", "(lang dune 3.0)" ];
      f client)
  in
  run (fun () -> with_dune_watch exec)
;;

let poll_exn client decl =
  let+ poll = Client.poll client decl in
  match poll with
  | Ok p -> p, ref []
  | Error e -> raise (Dune_rpc.Version_error.E e)
;;

let request_exn ?id client req n =
  Client.Versioned.prepare_request client req
  >>= function
  | Ok req -> Client.request ?id client req n
  | Error e -> raise (Dune_rpc.Version_error.E e)
;;

let flush_file_watcher client =
  request_exn client Request.flush_file_watcher ()
  >>| function
  | Ok `Ok -> ()
  | Ok `Not_in_watch_mode ->
    Code_error.raise "expected the RPC server to run in watch mode" []
  | Error e ->
    Code_error.raise
      "failed to flush the file watcher"
      [ "error", Response.Error.to_dyn e ]
;;

let print_diagnostics (poll, ids) =
  Client.Stream.next poll
  >>| function
  | None -> printfn "client: no more diagnostics"
  | Some diag -> on_diagnostic_event ids diag
;;

let diagnostic_with_build setup target =
  let exec _pid =
    run_client (fun client ->
      (* First we test for regular errors *)
      files (("dune-project", "(lang dune 3.0)") :: setup);
      let* () = dune_build client target in
      let* ((stream, _) as poll) = poll_exn client Dune_rpc.Public.Sub.diagnostic in
      let* () = print_diagnostics poll in
      Client.Stream.cancel stream)
  in
  run (fun () -> with_dune_watch exec)
;;

let%expect_test "error in dune file" =
  diagnostic_with_build [ "dune", "(library (name foo))" ] "foo.cma";
  [%expect
    {|
    Building foo.cma
    Build foo.cma succeeded
    <no diagnostics> |}]
;;

let%expect_test "related error" =
  diagnostic_with_build
    [ "dune", "(library (name foo))"; "foo.mli", "val x : int"; "foo.ml", "let x = true" ]
    "foo.cma";
  [%expect
    {|
    Building foo.cma
    Build foo.cma failed
    [ "Add"
    ; [ [ "directory"; "$CWD" ]
      ; [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/foo.ml" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/foo.ml" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "The implementation foo.ml does not match the interface foo.mli: \n\
             Values do not match: val x : bool is not included in val x : int\n\
             The type bool is not compatible with the type int\n\
             "
          ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"
        ; [ [ [ "loc"
              ; [ [ "start"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "0" ]
                    ; [ "pos_fname"; "$CWD/foo.mli" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ; [ "stop"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "11" ]
                    ; [ "pos_fname"; "$CWD/foo.mli" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ]
              ]
            ; [ "message"; [ "Verbatim"; "Expected declaration\n\
                                          " ] ]
            ]
          ; [ [ "loc"
              ; [ [ "start"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "4" ]
                    ; [ "pos_fname"; "$CWD/foo.ml" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ; [ "stop"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "5" ]
                    ; [ "pos_fname"; "$CWD/foo.ml" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ]
              ]
            ; [ "message"; [ "Verbatim"; "Actual declaration\n\
                                          " ] ]
            ]
          ]
        ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}];
  diagnostic_with_build
    [ "dune", "(library (name foo)) (executable (name foo))"; "foo.ml", "" ]
    "@check";
  [%expect
    {|
    Building @check
    Build @check failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "20" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "Module \"Foo\" is used in several stanzas:\n\
             To fix this error, you must specify explicit \"modules\" fields so that each\n\
             module belongs to only one stanza. Stanzas without an explicit \"modules\"\n\
             field use all modules in the directory by default. This applies to library,\n\
             executable, executables, test, tests, and melange.emit stanzas.\n\
             "
          ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"
        ; [ [ [ "loc"
              ; [ [ "start"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "21" ]
                    ; [ "pos_fname"; "$CWD/dune" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ; [ "stop"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "44" ]
                    ; [ "pos_fname"; "$CWD/dune" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ]
              ]
            ; [ "message"; [ "Verbatim"; "Used in this stanza\n\
                                          " ] ]
            ]
          ]
        ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "promotion" =
  diagnostic_with_build
    [ ( "dune"
      , {|
(rule (alias foo) (action (diff x x.gen)))
(rule (with-stdout-to x.gen (echo "toto")))
|}
      )
    ; "x", "titi"
    ]
    "(alias foo)";
  [%expect
    {|
    Building (alias foo)
    Build (alias foo) failed
    [ "Add"
    ; [ [ "directory"; "$CWD" ]
      ; [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/x" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/x" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "--- x\n\
             +++ x.gen\n\
             @@ -1 +1 @@\n\
             -titi\n\
             \\ No newline at end of file\n\
             +toto\n\
             \\ No newline at end of file\n\
             "
          ]
        ]
      ; [ "promotion"
        ; [ [ [ "in_build"; "$CWD/_build/.promotion-staging/x" ]
            ; [ "in_source"; "$CWD/x" ]
            ]
          ]
        ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "optional promotion" =
  diagnostic_with_build
    [ ( "dune"
      , {|
(rule
 (alias foo)
 (action
  (progn
   (with-stdout-to output.expected (echo "foo"))
   (with-stdout-to output.actual (echo "bar"))
   (diff? output.expected output.actual))))
|}
      )
    ]
    "(alias foo)";
  [%expect
    {|
    Building (alias foo)
    Build (alias foo) failed
    FAILURE: promotion file $CWD/_build/.promotion-staging/output.expected does not exist
    [ "Add"
    ; [ [ "directory"; "$CWD" ]
      ; [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/output.expected" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/output.expected" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "--- output.expected\n\
             +++ output.actual\n\
             @@ -1 +1 @@\n\
             -foo\n\
             \\ No newline at end of file\n\
             +bar\n\
             \\ No newline at end of file\n\
             "
          ]
        ]
      ; [ "promotion"
        ; [ [ [ "in_build"; "$CWD/_build/.promotion-staging/output.expected" ]
            ; [ "in_source"; "$CWD/output.expected" ]
            ]
          ]
        ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

(* Non-fatal compiler warnings aren't transferred to the RPC client. *)
let%expect_test "warning non-detection" =
  diagnostic_with_build
    [ "dune", "(executable (flags (-w +26)) (name foo))"
    ; "foo.ml", "let () = let x = 10 in ()"
    ]
    "./foo.exe";
  [%expect
    {|  
    Building ./foo.exe
    Build ./foo.exe succeeded
    <no diagnostics> |}]
;;

(* Compiler alerts aren't transferred to the RPC client. *)
let%expect_test "alert non-detection" =
  diagnostic_with_build
    [ "dune", "(executable (name foo))"
    ; ( "foo.ml"
      , {|
module A : sig

  val f : unit
  [@@alert foo "foobar"]

end = struct
  let f = ()
end

let () = A.f
|}
      )
    ]
    "./foo.exe";
  [%expect
    {|
    Building ./foo.exe
    Build ./foo.exe succeeded
    <no diagnostics> |}]
;;

let%expect_test "error from user rule" =
  diagnostic_with_build
    [ "dune", "(rule (target foo) (action (bash \"echo foobar\")))" ]
    "./foo";
  [%expect
    {|
    Building ./foo
    Build ./foo failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "49" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "Error: Rule failed to generate the following targets:\n\
             - foo\n\
             "
          ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ] |}]
;;

let%expect_test "library error location" =
  diagnostic_with_build
    [ "dune", "(library (name foo) (libraries fake-library))"; "foo.ml", "" ]
    "./foo.cma";
  [%expect
    {|
    Building ./foo.cma
    Build ./foo.cma failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "31" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "43" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "Error: Library \"fake-library\" not found.\n\
             -> required by library \"foo\" in _build/default\n\
             -> required by _build/default/.foo.objs/byte/foo.cmo\n\
             -> required by _build/default/foo.cma\n\
             "
          ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "create and fix error" =
  setup_diagnostics (fun client ->
    files [ "dune", "(executable (name foo))"; "foo.ml", "let () = print_endline 123" ];
    let* poll = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    [%expect
      {|
        <no diagnostics> |}];
    let* () = dune_build client "./foo.exe" in
    [%expect
      {|
        Building ./foo.exe
        Build ./foo.exe failed |}];
    let* () = print_diagnostics poll in
    [%expect
      {|
      [ "Add"
      ; [ [ "directory"; "$CWD" ]
        ; [ "id"; "0" ]
        ; [ "loc"
          ; [ [ "start"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "23" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "1" ]
                ]
              ]
            ; [ "stop"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "26" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "1" ]
                ]
              ]
            ]
          ]
        ; [ "message"
          ; [ "Verbatim"
            ; "The constant 123 has type int but an expression was expected of type\n\
              \  string\n\
               "
            ]
          ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "error" ]
        ; [ "targets"; [] ]
        ]
      ]
      |}];
    files [ "foo.ml", "let () = print_endline \"foo\"" ];
    let* () = flush_file_watcher client in
    let* () = dune_build client "./foo.exe" in
    [%expect
      {|
        Building ./foo.exe
        Build ./foo.exe succeeded |}];
    let+ () = print_diagnostics poll in
    [%expect
      {|
      [ "Remove"
      ; [ [ "directory"; "$CWD" ]
        ; [ "id"; "0" ]
        ; [ "loc"
          ; [ [ "start"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "23" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "1" ]
                ]
              ]
            ; [ "stop"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "26" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "1" ]
                ]
              ]
            ]
          ]
        ; [ "message"
          ; [ "Verbatim"
            ; "The constant 123 has type int but an expression was expected of type\n\
              \  string\n\
               "
            ]
          ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "error" ]
        ; [ "targets"; [] ]
        ]
      ]
      |}]);
  [%expect {| |}]
;;

let%expect_test "formatting dune files" =
  let exec _pid =
    run_client (fun client ->
      (* First we test for regular errors *)
      files [ "dune-project", "(lang dune 3.0)" ];
      let unformatted = "(\nlibrary (name foo\n))" in
      printfn "Unformatted:\n%s" unformatted;
      let run uri what =
        let+ res =
          request_exn client Request.format_dune_file (uri, `Contents unformatted)
        in
        match res with
        | Ok s -> printfn "Formatted (%s):\n%s" what s
        | Error e ->
          Format.eprintf
            "Error formatting:@.%s@."
            (Dyn.to_string (Response.Error.to_dyn e))
      in
      let* () = run Dune_rpc.Path.(relative dune_root "dune") "relative" in
      [%expect
        {|
          Unformatted:
          (
          library (name foo
          ))
          Formatted (relative):
          (library
           (name foo)) |}];
      let+ () =
        run (Dune_rpc.Path.absolute (Filename.concat (Sys.getcwd ()) "dune")) "absolute"
      in
      [%expect
        {|
          Formatted (absolute):
          (library
           (name foo)) |}])
  in
  run (fun () -> with_dune_watch exec);
  [%expect {| |}]
;;

let%expect_test "server_info after editing dune-workspace in passive watch mode" =
  let test () =
    files [ "dune-workspace", "(lang dune 3.0)\n(profile release)\n(context default)\n" ];
    with_dune_watch (fun _pid ->
      run_client (fun client ->
        let print_contexts label =
          let+ res = request_exn client Request.server_info () in
          match res with
          | Error e ->
            printfn "%s: Error: %s" label (Dyn.to_string (Response.Error.to_dyn e))
          | Ok info ->
            let contexts =
              List.map
                info.contexts
                ~f:(fun { Dune_rpc.Server_info.Context.name; profile } ->
                  sprintf "%s(%s)" name profile)
              |> String.concat ~sep:", "
            in
            printfn "%s: %s" label contexts
        in
        let* () = print_contexts "before" in
        files [ "dune-workspace", "(lang dune 3.0)\n(profile dev)\n(context default)\n" ];
        let* () = flush_file_watcher client in
        print_contexts "after"))
  in
  run test;
  [%expect
    {|
    before: default(release)
    after: default(dev) |}]
;;

let%expect_test "format_dune_file after editing dune-project in passive watch mode" =
  let test () =
    files [ "dune-project", "(lang dune 2.7)\n" ];
    let unformatted =
      "(library (name foo) (libraries aaaaaaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbbbbbb \
       cccccccccccccccccccc dddddddddddddddddddd))"
    in
    with_dune_watch (fun _pid ->
      run_client (fun client ->
        let uri = Dune_rpc.Path.(relative dune_root "dune") in
        let print_formatted label =
          let+ res =
            request_exn client Request.format_dune_file (uri, `Contents unformatted)
          in
          match res with
          | Ok s -> printfn "%s:\n%s" label s
          | Error e ->
            printfn "%s: Error: %s" label (Dyn.to_string (Response.Error.to_dyn e))
        in
        let* () = print_formatted "before" in
        files [ "dune-project", "(lang dune 3.0)\n" ];
        let* () = flush_file_watcher client in
        print_formatted "after"))
  in
  run test;
  [%expect
    {|
    before:
    (library
     (name foo)
     (libraries aaaaaaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbbbbbb cccccccccccccccccccc
       dddddddddddddddddddd))

    after:
    (library
     (name foo)
     (libraries
      aaaaaaaaaaaaaaaaaaaa
      bbbbbbbbbbbbbbbbbbbb
      cccccccccccccccccccc
      dddddddddddddddddddd)) |}]
;;

let%expect_test "promoting dune files" =
  let exec _pid =
    run_client (fun client ->
      (* First we test for regular errors *)
      let fname = "x" in
      let promoted = "x.gen" in
      files
        [ "dune-project", "(lang dune 3.0)"
        ; "x", "titi"
        ; ( "dune"
          , sprintf
              {|
(rule (alias foo) (action (diff %s %s)))
(rule (with-stdout-to %s (echo "toto")))
|}
              fname
              promoted
              promoted )
        ];
      let* () = dune_build client "(alias foo)" in
      [%expect
        {|
          Building (alias foo)
          Build (alias foo) failed |}];
      print_endline "attempting to promote";
      let+ res =
        request_exn client Request.promote Dune_rpc.Path.(relative dune_root fname)
      in
      (match res with
       | Ok () ->
         let contents = Io.String_path.read_file_exn fname in
         printfn "promoted file contents:\n%s" contents
       | Error e ->
         Format.eprintf
           "Error formatting:@.%s@."
           (Dyn.to_string (Dune_rpc.Response.Error.to_dyn e)));
      [%expect
        {|
        attempting to promote
        promoted file contents:
        toto
        |}])
  in
  run (fun () -> with_dune_watch exec);
  [%expect {| |}]
;;

let%expect_test "pending_promotions" =
  let exec _pid =
    run_client (fun client ->
      let cwd = Sys.getcwd () in
      let sanitize path =
        match String.drop_prefix path ~prefix:cwd with
        | None -> path
        | Some s -> "$CWD" ^ s
      in
      let print_pending () =
        let+ res = request_exn client Request.pending_promotions () in
        match res with
        | Error e ->
          Format.eprintf "Error:@.%s@." (Dyn.to_string (Response.Error.to_dyn e))
        | Ok [] -> print_endline "<no pending promotions>"
        | Ok items ->
          List.iter items ~f:(fun (p : Dune_rpc.Pending_promotion.t) ->
            let kind =
              match p.kind with
              | `File -> "file"
              | `Create_directory -> "create_directory"
              | `Delete -> "delete"
            in
            let correction =
              match p.correction with
              | None -> "none"
              | Some c -> sanitize c
            in
            printfn "[%s] %s <- %s" kind (sanitize p.source) correction)
      in
      let promote path =
        let+ res =
          request_exn client Request.promote Dune_rpc.Path.(relative dune_root path)
        in
        match res with
        | Ok () -> ()
        | Error e ->
          Format.eprintf "Error:@.%s@." (Dyn.to_string (Response.Error.to_dyn e))
      in
      ignore (Fpath.mkdir_p "expected" : Fpath.mkdir_p_result);
      files
        [ "dune-project", "(lang dune 3.23)\n(using directory-targets 0.1)"
        ; "expected/stale", "old"
        ; "x", "old-x"
        ; "y", "old-y"
        ; ( "dune"
          , {|
(rule (alias foo) (action (diff x x.gen)))
(rule (alias foo) (action (diff y y.gen)))
(rule (with-stdout-to x.gen (echo "new-x")))
(rule (with-stdout-to y.gen (echo "new-y")))
(rule (targets (dir actual)) (action (system "mkdir -p actual/empty")))
(rule (alias dirs) (action (diff expected actual)))
|}
          )
        ];
      let* () = print_pending () in
      [%expect {| <no pending promotions> |}];
      let* () = dune_build client "(alias foo)" in
      [%expect
        {|
          Building (alias foo)
          Build (alias foo) failed |}];
      let* () = print_pending () in
      [%expect
        {|
        [file] $CWD/x <- $CWD/_build/.promotion-staging/x
        [file] $CWD/y <- $CWD/_build/.promotion-staging/y |}];
      let* () = promote "x" in
      printfn "x after promote: %s" (Io.String_path.read_file_exn "x");
      let* () = print_pending () in
      [%expect
        {|
        x after promote: new-x
        [file] $CWD/y <- $CWD/_build/.promotion-staging/y |}];
      let* () = promote "y" in
      printfn "y after promote: %s" (Io.String_path.read_file_exn "y");
      let* () = print_pending () in
      [%expect
        {|
        y after promote: new-y
        <no pending promotions> |}];
      let* () = dune_build client "(alias dirs)" in
      let* () = print_pending () in
      [%expect
        {|
        Building (alias dirs)
        Build (alias dirs) failed
        [create_directory] $CWD/expected/empty <- none
        [delete] $CWD/expected/stale <- none |}];
      let* () = promote "expected/stale" in
      printfn "stale exists: %b" (Sys.file_exists "expected/stale");
      printfn "empty exists: %b" (Sys.file_exists "expected/empty");
      let* () = print_pending () in
      [%expect
        {|
        stale exists: false
        empty exists: false
        [create_directory] $CWD/expected/empty <- none |}];
      let* () = promote "expected/empty" in
      printfn "empty is a directory: %b" (Sys.is_directory "expected/empty");
      let+ () = print_pending () in
      [%expect
        {|
        empty is a directory: true
        <no pending promotions> |}])
  in
  run (fun () -> with_dune_watch exec);
  [%expect {| |}]
;;

let%expect_test "multiple errors in one file" =
  let source =
    {|
module A : sig

  val f : unit
  [@@alert foo "foobar"]

end = struct
  let f = ()
end

let f = A.f
let g = A.f
|}
  in
  setup_diagnostics (fun client ->
    files [ "dune", "(executable (name foo))"; "foo.ml", source ];
    let* poll = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    [%expect
      {|
        <no diagnostics> |}];
    let* () = dune_build client "./foo.exe" in
    [%expect
      {|
        Building ./foo.exe
        Build ./foo.exe failed |}];
    let+ () = print_diagnostics poll in
    [%expect
      {|
      [ "Add"
      ; [ [ "directory"; "$CWD" ]
        ; [ "id"; "0" ]
        ; [ "loc"
          ; [ [ "start"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "8" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "11" ]
                ]
              ]
            ; [ "stop"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "11" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "11" ]
                ]
              ]
            ]
          ]
        ; [ "message"; [ "Verbatim"; "foobar\n\
                                      " ] ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "warning" ]
        ; [ "targets"; [] ]
        ]
      ]
      [ "Add"
      ; [ [ "directory"; "$CWD" ]
        ; [ "id"; "1" ]
        ; [ "loc"
          ; [ [ "start"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "8" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "12" ]
                ]
              ]
            ; [ "stop"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "11" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "12" ]
                ]
              ]
            ]
          ]
        ; [ "message"; [ "Verbatim"; "foobar\n\
                                      " ] ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "warning" ]
        ; [ "targets"; [] ]
        ]
      ]
      [ "Add"
      ; [ [ "directory"; "$CWD" ]
        ; [ "id"; "2" ]
        ; [ "loc"
          ; [ [ "start"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "4" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "11" ]
                ]
              ]
            ; [ "stop"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "5" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "11" ]
                ]
              ]
            ]
          ]
        ; [ "message"; [ "Verbatim"; "unused value f.\n\
                                      " ] ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "error" ]
        ; [ "targets"; [] ]
        ]
      ]
      [ "Add"
      ; [ [ "directory"; "$CWD" ]
        ; [ "id"; "3" ]
        ; [ "loc"
          ; [ [ "start"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "4" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "12" ]
                ]
              ]
            ; [ "stop"
              ; [ [ "pos_bol"; "0" ]
                ; [ "pos_cnum"; "5" ]
                ; [ "pos_fname"; "$CWD/foo.ml" ]
                ; [ "pos_lnum"; "12" ]
                ]
              ]
            ]
          ]
        ; [ "message"; [ "Verbatim"; "unused value g.\n\
                                      " ] ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "error" ]
        ; [ "targets"; [] ]
        ]
      ]
      |}])
;;

let%expect_test "cyclic dependency error simple" =
  setup_diagnostics (fun client ->
    files
      [ "dune", "(executable (name foo))"; "foo.ml", "open Bar"; "bar.ml", "open Foo" ];
    let* poll = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    [%expect
      {|
        <no diagnostics> |}];
    let* () = dune_build client "./foo.exe" in
    [%expect
      {|
        Building ./foo.exe
        Build ./foo.exe failed |}];
    let+ () = print_diagnostics poll in
    [%expect
      {|
      [ "Add"
      ; [ [ "id"; "0" ]
        ; [ "message"
          ; [ "Verbatim"
            ; "Error: dependency cycle between modules in _build/default:\n\
              \   Foo\n\
               -> Bar\n\
               -> Foo\n\
               -> required by _build/default/foo.exe\n\
               "
            ]
          ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "error" ]
        ; [ "targets"; [] ]
        ]
      ]
      |}])
;;

let%expect_test "cyclic dependency error" =
  setup_diagnostics (fun client ->
    files
      [ "dune", "(executable (name foo))"
      ; "foo.ml", "open Bar"
      ; "bar.ml", "open Baz"
      ; "baz.ml", "open Bar"
      ];
    let* poll = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    [%expect
      {|
        <no diagnostics> |}];
    let* () = dune_build client "./foo.exe" in
    [%expect
      {|
        Building ./foo.exe
        Build ./foo.exe failed |}];
    let+ () = print_diagnostics poll in
    let backtrace_regex = Re.str "\\ " |> Re.compile in
    [%expect.output]
    |> String.split_lines
    |> List.filter ~f:(fun s -> not (Re.execp backtrace_regex s))
    |> String.concat ~sep:"\n"
    |> print_endline;
    [%expect
      {|
      [ "Add"
      ; [ [ "id"; "0" ]
        ; [ "message"
          ; [ "Verbatim"
            ; "Error: Dependency cycle between:\n\
               -> transitive deps of dune__exe__Baz.impl in _build/default\n\
               -> transitive deps of dune__exe__Bar.impl in _build/default\n\
               -> required by transitive deps of dune__exe__Foo.impl in _build/default\n\
               -> required by _build/default/foo.exe\n\
               "
            ]
          ]
        ; [ "promotion"; [] ]
        ; [ "related"; [] ]
        ; [ "severity"; "error" ]
        ; [ "targets"; [] ]
        ]
      ]
      |}])
;;

let%expect_test "get and set live concurrency" =
  let show_concurrency label = function
    | Error (e : Response.Error.t) ->
      printfn
        "%s: error (%s): %s"
        label
        (match e.kind with
         | Invalid_request -> "invalid_request"
         | Code_error -> "code_error"
         | Connection_dead -> "connection_dead")
        e.message
    | Ok n -> printfn "%s: -j=%d" label n
  in
  let test () =
    files [ "dune-project", "(lang dune 3.10)" ];
    with_dune_watch ~watch_mode_args:[ "--passive-watch-mode"; "-j"; "2" ] (fun _pid ->
      run_client (fun client ->
        let* r = request_exn client Request.get_concurrency () in
        show_concurrency "initial" r;
        let* r = request_exn client Request.set_concurrency 4 in
        show_concurrency "set 4" r;
        let* r = request_exn client Request.get_concurrency () in
        show_concurrency "after set 4" r;
        let* r = request_exn client Request.set_concurrency 0 in
        show_concurrency "invalid 0" r;
        let* r = request_exn client Request.set_concurrency (-2) in
        show_concurrency "invalid -2" r;
        let* r = request_exn client Request.get_concurrency () in
        show_concurrency "after invalid" r;
        let* r = request_exn client Request.set_concurrency 1 in
        show_concurrency "set 1" r;
        Fiber.return ()))
  in
  run test;
  [%expect
    {|
    initial: -j=2
    set 4: -j=4
    after set 4: -j=4
    invalid 0: error (invalid_request): Invalid concurrency 0: must be at least 1.
    invalid -2: error (invalid_request): Invalid concurrency -2: must be at least 1.
    after invalid: -j=4
    set 1: -j=1 |}]
;;

let cancellable_slow_action ~started ~cancelled =
  let script =
    sprintf
      {|set +e; pid=''; trap ': > "%s"; [ -n "$pid" ] && kill "$pid" 2>/dev/null; exit 0' TERM; : > '%s'; while :; do sleep 1 & pid=$!; wait "$pid"; done|}
      cancelled
      started
  in
  sprintf "(bash %S)" script
;;

let show_build label = function
  | Error (e : Response.Error.t) ->
    printfn "%s: rpc error: %s" label (Dyn.to_string (Response.Error.to_dyn e))
  | Ok Dune_rpc.Build_outcome_with_diagnostics.Success -> printfn "%s: succeeded" label
  | Ok (Failure _) -> printfn "%s: failed" label
;;

let%expect_test "cancel individual build request without closing session" =
  let test () =
    let markers = Temp.create Dir ~prefix:"cancel" ~suffix:"markers" |> Path.to_string in
    let marker name = Filename.concat markers name in
    let keep_started = marker "keep_started" in
    let keep_release = marker "keep_release" in
    let slow_started = marker "slow_started" in
    let slow_cancelled = marker "slow_cancelled" in
    let slow2_started = marker "slow2_started" in
    let slow2_cancelled = marker "slow2_cancelled" in
    let dune_file =
      Printf.sprintf
        {|
(rule
 (target keep)
 (deps (sandbox none))
 (action
  (bash "touch '%s'; while [ ! -e '%s' ]; do sleep 0.01; done; echo keep > keep")))

(rule
 (target slow)
 (deps (sandbox none))
 (action
  %s))

(rule
 (target slow2)
 (deps (sandbox none))
 (action
  %s))

(rule
 (target after)
 (action (with-stdout-to after (echo after))))
|}
        keep_started
        keep_release
        (cancellable_slow_action ~started:slow_started ~cancelled:slow_cancelled)
        (cancellable_slow_action ~started:slow2_started ~cancelled:slow2_cancelled)
    in
    files [ "dune-project", "(lang dune 3.10)"; "dune", dune_file ];
    with_dune_watch ~watch_mode_args:[ "--passive-watch-mode"; "-j"; "2" ] (fun _pid ->
      run_client (fun client ->
        Client.Versioned.prepare_notification
          client
          Dune_rpc.Public.Notification.cancel_request
        >>= function
        | Error _ ->
          printfn "cancel-request: unsupported";
          Fiber.return ()
        | Ok cancel ->
          let* build =
            Client.Versioned.prepare_request client Request.build
            >>| function
            | Ok req -> req
            | Error e -> raise (Dune_rpc.Version_error.E e)
          in
          let* ping =
            Client.Versioned.prepare_request client Request.ping
            >>| function
            | Ok req -> req
            | Error e -> raise (Dune_rpc.Version_error.E e)
          in
          let req_keep = Dune_rpc.Id.make (Atom "req-keep") in
          let req_slow = Dune_rpc.Id.make (Atom "req-slow") in
          let req_unknown = Dune_rpc.Id.make (Atom "req-unknown") in
          let req_only = Dune_rpc.Id.make (Atom "req-only") in
          let* keep_res, () =
            Fiber.fork_and_join
              (fun () -> Client.request ~id:req_keep client build [ "keep" ])
              (fun () ->
                 let* () = wait_for_file keep_started in
                 let* slow_res, () =
                   Fiber.fork_and_join
                     (fun () -> Client.request ~id:req_slow client build [ "slow" ])
                     (fun () ->
                        let* () = wait_for_file slow_started in
                        let* () = Client.notification client cancel req_slow in
                        wait_for_file slow_cancelled)
                 in
                 show_build "slow" slow_res;
                 printfn "slow action cancelled: %b" (Sys.file_exists slow_cancelled);
                 let* ping_res = Client.request client ping () in
                 printfn
                   "ping after cancel: %s"
                   (match ping_res with
                    | Ok () -> "ok"
                    | Error _ -> "error");
                 let* () = Client.notification client cancel req_unknown in
                 let* ping_res2 = Client.request client ping () in
                 printfn
                   "ping after unknown cancel: %s"
                   (match ping_res2 with
                    | Ok () -> "ok"
                    | Error _ -> "error");
                 Io.String_path.write_file_exn keep_release "";
                 Fiber.return ())
          in
          show_build "keep" keep_res;
          printfn "slow output exists: %b" (Sys.file_exists "_build/default/slow");
          printfn
            "keep output: %s"
            (String.trim (Io.String_path.read_file_exn "_build/default/keep"));
          let* only_res, () =
            Fiber.fork_and_join
              (fun () -> Client.request ~id:req_only client build [ "slow2" ])
              (fun () ->
                 let* () = wait_for_file slow2_started in
                 let* () = Client.notification client cancel req_only in
                 wait_for_file slow2_cancelled)
          in
          show_build "only" only_res;
          printfn "only action cancelled: %b" (Sys.file_exists slow2_cancelled);
          let* after_res = Client.request client build [ "after" ] in
          show_build "after" after_res;
          printfn
            "after output: %s"
            (String.trim (Io.String_path.read_file_exn "_build/default/after"));
          Fiber.return ()))
  in
  run test;
  [%expect
    {|
    slow: failed
    slow action cancelled: true
    ping after cancel: ok
    ping after unknown cancel: ok
    keep: succeeded
    slow output exists: false
    keep output: keep
    only: failed
    only action cancelled: true
    after: succeeded
    after output: after |}]
;;

let%expect_test "build cancellation and disconnect are scoped to the RPC session" =
  let test () =
    let markers = Temp.create Dir ~prefix:"rpc" ~suffix:"sessions" in
    let marker name = Path.to_string (Path.relative markers name) in
    let keep_started = marker "keep-started" in
    let keep_release = marker "keep-release" in
    let other_started = marker "other-started" in
    let other_cancelled = marker "other-cancelled" in
    let gone_started = marker "gone-started" in
    let gone_cancelled = marker "gone-cancelled" in
    let dune_file =
      sprintf
        {|
(rule
 (target keep)
 (deps (sandbox none))
 (action
  (bash "touch '%s'; while [ ! -e '%s' ]; do sleep 0.01; done; echo keep > keep")))

(rule (target other) (deps (sandbox none)) (action %s))
(rule (target gone) (deps (sandbox none)) (action %s))
(rule (target both) (deps keep gone) (action (write-file both "")))
|}
        keep_started
        keep_release
        (cancellable_slow_action ~started:other_started ~cancelled:other_cancelled)
        (cancellable_slow_action ~started:gone_started ~cancelled:gone_cancelled)
    in
    files [ "dune-project", "(lang dune 3.10)"; "dune", dune_file ];
    let id = Dune_rpc.Id.make (Atom "same-id") in
    let cancel_other client =
      let* cancel =
        Client.Versioned.prepare_notification
          client
          Dune_rpc.Public.Notification.cancel_request
        >>| function
        | Ok cancel -> cancel
        | Error e -> raise (Dune_rpc.Version_error.E e)
      in
      let* other, () =
        Fiber.fork_and_join
          (fun () -> request_exn ~id client Request.build [ "other" ])
          (fun () ->
             let* () = wait_for_file other_started in
             let* () = Client.notification client cancel id in
             wait_for_file other_cancelled)
      in
      show_build "other" other;
      let+ ping = request_exn client Request.ping () in
      printfn
        "ping after cancel: %s"
        (match ping with
         | Ok () -> "ok"
         | Error _ -> "error")
    in
    with_dune_watch ~watch_mode_args:[ "--passive-watch-mode"; "-j"; "2" ] (fun _pid ->
      run_client (fun client ->
        let* keep, () =
          Fiber.fork_and_join
            (fun () -> request_exn ~id client Request.build [ "keep" ])
            (fun () ->
               let* () = wait_for_file keep_started in
               (* A second session reuses the first session's outstanding request id. *)
               let* () = with_client cancel_other in
               (* The disconnecting client needs both [keep] and [gone]. Only
                  [gone] should be cancelled when that client leaves. *)
               let+ () =
                 run_rpc_build_and_disconnect
                   ~target:"both"
                   ~ready_file:gone_started
                   ~cancelled_file:gone_cancelled
               in
               Io.String_path.write_file_exn keep_release "")
        in
        show_build "keep" keep;
        printfn
          "keep output: %s"
          (String.trim (Io.String_path.read_file_exn "_build/default/keep"));
        Fiber.return ()))
  in
  run test;
  [%expect
    {|
    other: failed
    ping after cancel: ok
    keep: succeeded
    keep output: keep |}]
;;

let%expect_test "progress after --stop-on-first-error" =
  let test () =
    let markers =
      Temp.create Dir ~prefix:"stop-on-first" ~suffix:"markers" |> Path.to_string
    in
    let slow_started = Filename.concat markers "slow_started" in
    let dune_file =
      Printf.sprintf
        {|
(rule
 (target slow)
 (deps (sandbox none))
 (action
  (bash "touch '%s'; while true; do sleep 1; done")))

(rule
 (target fail)
 (deps (sandbox none))
 (action
  (bash "while [ ! -e '%s' ]; do sleep 0.01; done; exit 1")))

(alias
 (name all)
 (deps slow fail))
|}
        slow_started
        slow_started
    in
    files [ "dune-project", "(lang dune 3.10)"; "dune", dune_file ];
    with_dune_watch
      ~watch_mode_args:[ "--passive-watch-mode"; "-j"; "2"; "--stop-on-first-error" ]
      (fun _pid ->
         run_client (fun client ->
           let* () = dune_build client "(alias all)" in
           let* stream, _ = poll_exn client Dune_rpc.Public.Sub.progress in
           let rec wait_terminal () =
             Client.Stream.next stream
             >>= function
             | None -> Fiber.return "closed"
             | Some (Waiting | In_progress _) -> wait_terminal ()
             | Some Failed -> Fiber.return "failed"
             | Some Interrupted -> Fiber.return "interrupted"
             | Some Success -> Fiber.return "success"
           in
           let* status = wait_terminal () in
           printfn "progress: %s" status;
           Client.Stream.cancel stream))
  in
  run test;
  [%expect
    {|
    Building (alias all)
    Build (alias all) failed
    progress: failed |}]
;;

let%expect_test "diagnostic ID stability across rebuilds" =
  let same_id a b = Ordering.is_eq (Diagnostic.Id.compare a b) in
  let file_of (d : Diagnostic.t) =
    match d.loc with
    | None -> "<none>"
    | Some { Lexbuf.Loc.start = { Lexing.pos_fname; _ }; _ } ->
      Filename.basename pos_fname
  in
  let next_events stream =
    Client.Stream.next stream
    >>| function
    | Some events -> events
    | None -> Code_error.raise "unexpected end of diagnostic stream" []
  in
  let print_events ~a_id ~b_id events =
    let tag id =
      match a_id, b_id with
      | Some a, _ when same_id id a -> "same-a"
      | _, Some b when same_id id b -> "same-b"
      | _, _ -> "other"
    in
    List.map events ~f:(fun (e : Diagnostic.Event.t) ->
      match e with
      | Add d -> sprintf "Add %s %s" (file_of d) (tag d.id)
      | Remove d -> sprintf "Remove %s %s" (file_of d) (tag d.id))
    |> List.sort ~compare:String.compare
    |> List.iter ~f:print_endline
  in
  let find_added_id events name =
    List.find_map events ~f:(fun (e : Diagnostic.Event.t) ->
      match e with
      | Add d when String.equal (file_of d) name -> Some d.id
      | Add _ | Remove _ -> None)
  in
  setup_diagnostics (fun client ->
    files
      [ "dune", "(library (name foo))"
      ; "a.ml", "let () = print_endline 123"
      ; "b.ml", "let () = ()"
      ];
    let* stream, _ = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* initial = next_events stream in
    printfn "initial: %d" (List.length initial);
    let* () = dune_build client "(alias check)" in
    let* events1 = next_events stream in
    let a_id = find_added_id events1 "a.ml" in
    print_endline "after build 1:";
    print_events ~a_id ~b_id:None events1;
    files
      [ "a.ml", "let () = print_endline 123 (* keep *)"
      ; "b.ml", "let () = print_endline 456"
      ];
    let* () = flush_file_watcher client in
    let* () = dune_build client "(alias check)" in
    let* events2 = next_events stream in
    let b_id = find_added_id events2 "b.ml" in
    print_endline "after build 2:";
    print_events ~a_id ~b_id events2;
    files [ "b.ml", "let () = ()" ];
    let* () = flush_file_watcher client in
    let* () = dune_build client "(alias check)" in
    let* events3 = next_events stream in
    print_endline "after build 3:";
    print_events ~a_id ~b_id events3;
    Client.Stream.cancel stream);
  [%expect
    {|
    initial: 0
    Building (alias check)
    Build (alias check) failed
    after build 1:
    Add a.ml same-a
    Building (alias check)
    Build (alias check) failed
    after build 2:
    Add a.ml other
    Add b.ml same-b
    Remove a.ml same-a
    Building (alias check)
    Build (alias check) failed
    after build 3:
    Add a.ml other
    Remove a.ml other
    Remove b.ml same-b |}]
;;

let show_progress = function
  | Dune_rpc.Progress.Waiting -> "Waiting"
  | In_progress _ -> "In_progress"
  | Failed -> "Failed"
  | Interrupted -> "Interrupted"
  | Success -> "Success"
;;

let rec wait_for_settled_progress ?(interrupted_retries = 5) client =
  let* poller =
    Client.poll client Dune_rpc.Public.Sub.progress
    >>| function
    | Ok p -> p
    | Error e -> raise (Dune_rpc.Version_error.E e)
  in
  let rec wait_not_in_progress () =
    Client.Stream.next poller
    >>= function
    | None -> Code_error.raise "progress stream closed unexpectedly" []
    | Some (Dune_rpc.Progress.In_progress _) -> wait_not_in_progress ()
    | Some p ->
      let+ () = Client.Stream.cancel poller in
      p
  in
  wait_not_in_progress ()
  >>= function
  | Interrupted when interrupted_retries > 0 ->
    let* () = sleep 0.2 in
    wait_for_settled_progress ~interrupted_retries:(interrupted_retries - 1) client
  | p -> Fiber.return p
;;

let%expect_test "progress after --stop-on-first-error in passive watch mode" =
  let test () =
    let markers = Temp.create Dir ~prefix:"dune_rpc" ~suffix:"stop_first_passive" in
    let marker name = Path.to_string (Path.relative markers name) in
    let slow_started = marker "slow-started" in
    let slow_cancelled = marker "slow-cancelled" in
    let dune_file =
      sprintf
        {|
(rule
 (target slow)
 (deps (sandbox none))
 (action
  %s))

(rule
 (target fail)
 (deps (sandbox none))
 (action
  (bash "while [ ! -f '%s' ]; do sleep 0.01; done; exit 1")))
|}
        (cancellable_slow_action ~started:slow_started ~cancelled:slow_cancelled)
        slow_started
    in
    files [ "dune-project", "(lang dune 3.10)"; "dune", dune_file ];
    with_dune_watch
      ~watch_mode_args:[ "--passive-watch-mode"; "--stop-on-first-error"; "-j"; "2" ]
      (fun _pid ->
         run_client (fun client ->
           let* req =
             Client.Versioned.prepare_request client Request.build
             >>| function
             | Ok req -> req
             | Error e -> raise (Dune_rpc.Version_error.E e)
           in
           let* res = Client.request client req [ "slow"; "fail" ] in
           (match res with
            | Ok Success -> printfn "build: Success"
            | Ok (Failure _) -> printfn "build: Failure"
            | Error e ->
              printfn "build: Error %s" (Dyn.to_string (Response.Error.to_dyn e)));
           let* () = wait_for_file slow_cancelled in
           let+ progress = wait_for_settled_progress client in
           printfn "progress: %s" (show_progress progress)))
  in
  run test;
  [%expect
    {|
    build: Failure
    progress: Failed |}]
;;

let%expect_test "progress after --stop-on-first-error in eager watch mode" =
  let test () =
    let markers = Temp.create Dir ~prefix:"dune_rpc" ~suffix:"stop_first_eager" in
    let marker name = Path.to_string (Path.relative markers name) in
    let slow_started = marker "slow-started" in
    let slow_cancelled = marker "slow-cancelled" in
    let dune_file =
      sprintf
        {|
(rule
 (alias default)
 (target slow)
 (deps (sandbox none))
 (action
  %s))

(rule
 (alias default)
 (target fail)
 (deps (sandbox none))
 (action
  (bash "while [ ! -f '%s' ]; do sleep 0.01; done; exit 1")))
|}
        (cancellable_slow_action ~started:slow_started ~cancelled:slow_cancelled)
        slow_started
    in
    files [ "dune-project", "(lang dune 3.10)"; "dune", dune_file ];
    with_dune_watch
      ~watch_mode_args:[ "-w"; "--stop-on-first-error"; "-j"; "2"; "@default" ]
      (fun _pid ->
         run_client (fun client ->
           let* () = wait_for_file slow_cancelled in
           let+ progress = wait_for_settled_progress client in
           printfn "progress: %s" (show_progress progress)))
  in
  run test;
  [%expect {| progress: Failed |}]
;;

let%expect_test "progress after sole RPC client disconnects in passive watch mode" =
  let test () =
    let markers = Temp.create Dir ~prefix:"dune_rpc" ~suffix:"disconnect_passive" in
    let marker name = Path.to_string (Path.relative markers name) in
    let slow_started = marker "slow-started" in
    let slow_cancelled = marker "slow-cancelled" in
    let dune_file =
      sprintf
        {|
(rule
 (target slow)
 (deps (sandbox none))
 (action
  %s))
|}
        (cancellable_slow_action ~started:slow_started ~cancelled:slow_cancelled)
    in
    files [ "dune-project", "(lang dune 3.10)"; "dune", dune_file ];
    with_dune_watch ~watch_mode_args:[ "--passive-watch-mode" ] (fun _pid ->
      run_client (fun client ->
        let* () =
          run_rpc_build_and_disconnect
            ~target:"slow"
            ~ready_file:slow_started
            ~cancelled_file:slow_cancelled
        in
        let+ progress = wait_for_settled_progress client in
        printfn "progress: %s" (show_progress progress)))
  in
  run test;
  [%expect {| progress: Interrupted |}]
;;

let%expect_test "progress after sole RPC client disconnects in eager watch mode" =
  let test () =
    let markers = Temp.create Dir ~prefix:"dune_rpc" ~suffix:"disconnect_eager" in
    let marker name = Path.to_string (Path.relative markers name) in
    let initial_done = marker "initial-done" in
    let slow_started = marker "slow-started" in
    let slow_cancelled = marker "slow-cancelled" in
    let dune_file =
      sprintf
        {|
(rule
 (alias default)
 (target ok)
 (deps (sandbox none))
 (action (bash "touch '%s'; echo ok > ok")))

(rule
 (target slow)
 (deps (sandbox none))
 (action
  %s))
|}
        initial_done
        (cancellable_slow_action ~started:slow_started ~cancelled:slow_cancelled)
    in
    files [ "dune-project", "(lang dune 3.10)"; "dune", dune_file ];
    with_dune_watch ~watch_mode_args:[ "-w"; "@default" ] (fun _pid ->
      run_client (fun client ->
        let* () = wait_for_file initial_done in
        let* () = flush_file_watcher client in
        let* initial_progress = wait_for_settled_progress client in
        printfn "initial: %s" (show_progress initial_progress);
        let* () =
          run_rpc_build_and_disconnect
            ~target:"slow"
            ~ready_file:slow_started
            ~cancelled_file:slow_cancelled
        in
        let+ progress = wait_for_settled_progress client in
        printfn "after disconnect: %s" (show_progress progress)))
  in
  run test;
  [%expect
    {|
    initial: Success
    after disconnect: Interrupted |}]
;;

let%expect_test "dune file syntax error and recovery" =
  setup_diagnostics (fun client ->
    ignore (Fpath.mkdir_p "sub" : Fpath.mkdir_p_result);
    files [ "sub/dune", "(library (name foo)" ];
    let* () = flush_file_watcher client in
    let* ((stream, _) as poll) = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    let* () = dune_build client "(alias all)" in
    let* () = print_diagnostics poll in
    files [ "sub/dune", "(library (name foo))" ];
    let* () = flush_file_watcher client in
    let* () = dune_build client "(alias all)" in
    let* () = print_diagnostics poll in
    Client.Stream.cancel stream);
  [%expect
    {|
    <no diagnostics>
    Building (alias all)
    Build (alias all) failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "19" ]
              ; [ "pos_fname"; "$CWD/sub/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "19" ]
              ; [ "pos_fname"; "$CWD/sub/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Error: unclosed parenthesis at end of input\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    Building (alias all)
    Build (alias all) succeeded
    [ "Remove"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "19" ]
              ; [ "pos_fname"; "$CWD/sub/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "19" ]
              ; [ "pos_fname"; "$CWD/sub/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Error: unclosed parenthesis at end of input\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "dune file unknown field error" =
  diagnostic_with_build
    [ "dune", "(library (name foo) (unknown_field bar))" ]
    "(alias all)";
  [%expect
    {|
    Building (alias all)
    Build (alias all) failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "21" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "34" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Error: Unknown field \"unknown_field\"\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "dune-project error and recovery" =
  let exec _pid =
    run_client (fun client ->
      files [ "dune-project", "(lang dune 3.0)\n(invalid_stanza foo)\n" ];
      let* () = flush_file_watcher client in
      let* ((stream, _) as poll) = poll_exn client Dune_rpc.Public.Sub.diagnostic in
      let* () = print_diagnostics poll in
      let* () = dune_build client "(alias all)" in
      let* () = print_diagnostics poll in
      files [ "dune-project", "(lang dune 3.0)\n" ];
      let* () = flush_file_watcher client in
      let* () = dune_build client "(alias all)" in
      let* () = print_diagnostics poll in
      Client.Stream.cancel stream)
  in
  run (fun () -> with_dune_watch exec);
  [%expect
    {|
    <no diagnostics>
    Building (alias all)
    Build (alias all) failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "17" ]
              ; [ "pos_fname"; "$CWD/dune-project" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "31" ]
              ; [ "pos_fname"; "$CWD/dune-project" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Error: Unknown field \"invalid_stanza\"\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    Building (alias all)
    Build (alias all) succeeded
    [ "Remove"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "17" ]
              ; [ "pos_fname"; "$CWD/dune-project" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "31" ]
              ; [ "pos_fname"; "$CWD/dune-project" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Error: Unknown field \"invalid_stanza\"\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "dune-workspace error and recovery" =
  let exec _pid =
    run_client (fun client ->
      files
        [ "dune-project", "(lang dune 3.0)\n"
        ; "dune-workspace", "(lang dune 3.0)\n(invalid_stanza foo)\n"
        ];
      let* () = flush_file_watcher client in
      let* ((stream, _) as poll) = poll_exn client Dune_rpc.Public.Sub.diagnostic in
      let* () = print_diagnostics poll in
      let* () = dune_build client "(alias all)" in
      let* () = print_diagnostics poll in
      files [ "dune-workspace", "(lang dune 3.0)\n" ];
      let* () = flush_file_watcher client in
      let* () = dune_build client "(alias all)" in
      let* () = print_diagnostics poll in
      Client.Stream.cancel stream)
  in
  run (fun () -> with_dune_watch exec);
  [%expect
    {|
    <no diagnostics>
    Building (alias all)
    Build (alias all) failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "17" ]
              ; [ "pos_fname"; "$CWD/dune-workspace" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "31" ]
              ; [ "pos_fname"; "$CWD/dune-workspace" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Error: Unknown field \"invalid_stanza\"\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    Building (alias all)
    Build (alias all) succeeded
    [ "Remove"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "17" ]
              ; [ "pos_fname"; "$CWD/dune-workspace" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "31" ]
              ; [ "pos_fname"; "$CWD/dune-workspace" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Error: Unknown field \"invalid_stanza\"\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "duplicate rule target conflict" =
  diagnostic_with_build
    [ ( "dune"
      , {|
(rule
 (target foo)
 (action (write-file foo "a")))

(rule
 (target foo)
 (action (write-file foo "b")))
|}
      )
    ]
    "foo";
  [%expect
    {|
    Building foo
    Build foo failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "54" ]
              ; [ "pos_cnum"; "54" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "6" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "74" ]
              ; [ "pos_cnum"; "105" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "8" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "Multiple rules generated for _build/default/foo.\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"
        ; [ [ [ "loc"
              ; [ [ "start"
                  ; [ [ "pos_bol"; "1" ]
                    ; [ "pos_cnum"; "1" ]
                    ; [ "pos_fname"; "$CWD/dune" ]
                    ; [ "pos_lnum"; "2" ]
                    ]
                  ]
                ; [ "stop"
                  ; [ [ "pos_bol"; "21" ]
                    ; [ "pos_cnum"; "52" ]
                    ; [ "pos_fname"; "$CWD/dune" ]
                    ; [ "pos_lnum"; "4" ]
                    ]
                  ]
                ]
              ]
            ; [ "message"; [ "Verbatim"; "Conflicting rule defined here\n\
                                          " ] ]
            ]
          ]
        ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "rule and source file target conflict" =
  diagnostic_with_build
    [ "foo", "source"
    ; ( "dune"
      , {|
(rule
 (target foo)
 (action (write-file foo "generated")))
|}
      )
    ]
    "foo";
  [%expect
    {|
    Building foo
    Build foo failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "1" ]
              ; [ "pos_cnum"; "1" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "21" ]
              ; [ "pos_cnum"; "60" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "4" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "Multiple rules generated for _build/default/foo (conflicts with file present\n\
             in source tree).\n\
             Hint: rm -f foo\n\
             "
          ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "duplicate dune stanza error" =
  setup_diagnostics (fun client ->
    ignore (Fpath.mkdir_p "sub" : Fpath.mkdir_p_result);
    files [ "dune", "(subdir sub (dirs :standard))\n"; "sub/dune", "(dirs :standard)\n" ];
    let* () = flush_file_watcher client in
    let* () = dune_build client "(alias all)" in
    let* ((stream, _) as poll) = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    Client.Stream.cancel stream);
  [%expect
    {|
    Building (alias all)
    Build (alias all) failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "6" ]
              ; [ "pos_fname"; "$CWD/sub/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "15" ]
              ; [ "pos_fname"; "$CWD/sub/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"; [ "Verbatim"; "This stanza was already specified.\n\
                                    " ] ]
      ; [ "promotion"; [] ]
      ; [ "related"
        ; [ [ [ "loc"
              ; [ [ "start"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "18" ]
                    ; [ "pos_fname"; "$CWD/dune" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ; [ "stop"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "27" ]
                    ; [ "pos_fname"; "$CWD/dune" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ]
              ]
            ; [ "message"; [ "Verbatim"; "Already defined here\n\
                                          " ] ]
            ]
          ]
        ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "duplicate package definition error" =
  setup_diagnostics (fun client ->
    ignore (Fpath.mkdir_p "sub" : Fpath.mkdir_p_result);
    files
      [ "dune-project", "(lang dune 3.0)\n(package (name foo))\n"
      ; "sub/dune-project", "(lang dune 3.0)\n(package (name foo))\n"
      ];
    let* () = flush_file_watcher client in
    let* () = dune_build client "(alias all)" in
    let* ((stream, _) as poll) = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    Client.Stream.cancel stream);
  [%expect
    {|
    Building (alias all)
    Build (alias all) failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "16" ]
              ; [ "pos_fname"; "$CWD/sub/dune-project" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "16" ]
              ; [ "pos_cnum"; "36" ]
              ; [ "pos_fname"; "$CWD/sub/dune-project" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"; "The package \"foo\" is defined more than once.\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"
        ; [ [ [ "loc"
              ; [ [ "start"
                  ; [ [ "pos_bol"; "16" ]
                    ; [ "pos_cnum"; "16" ]
                    ; [ "pos_fname"; "$CWD/dune-project" ]
                    ; [ "pos_lnum"; "2" ]
                    ]
                  ]
                ; [ "stop"
                  ; [ [ "pos_bol"; "16" ]
                    ; [ "pos_cnum"; "36" ]
                    ; [ "pos_fname"; "$CWD/dune-project" ]
                    ; [ "pos_lnum"; "2" ]
                    ]
                  ]
                ]
              ]
            ; [ "message"; [ "Verbatim"; "Already defined here\n\
                                          " ] ]
            ]
          ]
        ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "duplicate library name error" =
  setup_diagnostics (fun client ->
    ignore (Fpath.mkdir_p "a" : Fpath.mkdir_p_result);
    ignore (Fpath.mkdir_p "b" : Fpath.mkdir_p_result);
    files
      [ "a/dune", "(library (name foo))\n"
      ; "a/foo.ml", ""
      ; "b/dune", "(library (name foo))\n"
      ; "b/foo.ml", ""
      ; "dune", "(executable (name main) (libraries foo))\n"
      ; "main.ml", ""
      ];
    let* () = flush_file_watcher client in
    let* () = dune_build client "./main.exe" in
    let* ((stream, _) as poll) = poll_exn client Dune_rpc.Public.Sub.diagnostic in
    let* () = print_diagnostics poll in
    Client.Stream.cancel stream);
  [%expect
    {|
    Building ./main.exe
    Build ./main.exe failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "0" ]
              ; [ "pos_fname"; "$CWD/a/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "20" ]
              ; [ "pos_fname"; "$CWD/a/dune" ]
              ; [ "pos_lnum"; "1" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "Library with name \"foo\" is already defined. Either change one of the names,\n\
             or enable them conditionally using the 'enabled_if' field.\n\
             "
          ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"
        ; [ [ [ "loc"
              ; [ [ "start"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "0" ]
                    ; [ "pos_fname"; "$CWD/b/dune" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ; [ "stop"
                  ; [ [ "pos_bol"; "0" ]
                    ; [ "pos_cnum"; "20" ]
                    ; [ "pos_fname"; "$CWD/b/dune" ]
                    ; [ "pos_lnum"; "1" ]
                    ]
                  ]
                ]
              ]
            ; [ "message"; [ "Verbatim"; "Already defined here\n\
                                          " ] ]
            ]
          ]
        ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "ocaml-syntax dune file error" =
  diagnostic_with_build
    [ "dune", "(* -*- tuareg -*- *)\nlet () = Jbuild_plugin.V1.send 123\n" ]
    "(alias all)";
  [%expect
    {|
    Building (alias all)
    Build (alias all) failed
    [ "Add"
    ; [ [ "directory"; "$CWD" ]
      ; [ "id"; "0" ]
      ; [ "loc"
        ; [ [ "start"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "31" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ; [ "stop"
            ; [ [ "pos_bol"; "0" ]
              ; [ "pos_cnum"; "34" ]
              ; [ "pos_fname"; "$CWD/dune" ]
              ; [ "pos_lnum"; "2" ]
              ]
            ]
          ]
        ]
      ; [ "message"
        ; [ "Verbatim"
          ; "The constant 123 has type int but an expression was expected of type\n\
            \  string\n\
             "
          ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;

let%expect_test "no rule found error" =
  diagnostic_with_build [] "missing_target";
  [%expect
    {|
    Building missing_target
    Build missing_target failed
    [ "Add"
    ; [ [ "id"; "0" ]
      ; [ "message"
        ; [ "Verbatim"; "Error: Don't know how to build missing_target\n\
                         " ]
        ]
      ; [ "promotion"; [] ]
      ; [ "related"; [] ]
      ; [ "severity"; "error" ]
      ; [ "targets"; [] ]
      ]
    ]
    |}]
;;
