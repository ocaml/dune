open Stdune
open Fiber.O
module Dune_rpc = Dune_rpc.Private
open Dune_rpc
open Rpc.Server
open Common
open Drpc

let () = Printexc.record_backtrace false

let init ?(id = Id.make (Csexp.Atom "test-client")) ?(version = 1, 1) () =
  { Initialize.Request.dune_version = version
  ; protocol_version = Protocol.latest_version
  ; id
  }
;;

let%expect_test "connection error includes rpc endpoint" =
  let where : Dune_rpc.Where.t = `Ip (`Host "invalid host", `Port 8587) in
  let result =
    Scheduler.run (Scheduler.create ()) (Rpc.Client.Connection.connect where)
  in
  (match result with
   | Ok _ -> assert false
   | Error message ->
     (match Stdune.User_message.to_string message |> String.split_lines with
      | [] -> ()
      | line :: _ -> print_endline line));
  [%expect {| failed to connect to RPC server tcp:host=invalid%20host,port=8587 |}]
;;

let%expect_test "Where.of_env rejects leading delimiter characters without raising" =
  List.iter [ "=foo"; ",foo"; ";foo" ] ~f:(fun input ->
    let env = Env.add Env.empty ~var:Where.env_var ~value:input in
    let result =
      match Where.of_env env with
      | Ok _ -> "ok"
      | Error (`Exn (Where.E (Invalid_where _))) -> "Error (Invalid_where)"
      | Error (`Exn exn) -> "Error " ^ Printexc.to_string exn
      | Error `Missing -> "Error Missing"
      | exception exn -> "raised " ^ Printexc.to_string exn
    in
    printfn "%S -> %s" input result);
  [%expect
    {|
    "=foo" -> Error (Invalid_where)
    ",foo" -> Error (Invalid_where)
    ";foo" -> Error (Invalid_where) |}]
;;

let%expect_test "initialize scheduler with rpc" =
  let handler = Handler.create ~on_init () in
  let init = init () in
  test
    ~init
    ~client:(fun _ ->
      printfn "client: connected. now terminating";
      Fiber.return ())
    ~handler
    ();
  [%expect
    {|
    client: connected. now terminating
    server: finished. |}]
;;

let%expect_test "no methods in common" =
  let handler = Handler.create ~on_init () in
  let init = init ~version:(2, 5) () in
  test ~init ~real_methods:false ~client:(fun _ -> assert false) ~handler ();
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  ( "Server_aborted\
   \n  [ [ \"message\"; \"Server and client have no method versions in common\" ] ]") |}]
;;

let%expect_test "Menu.select_common handles duplicate remote methods" =
  let meth = Method.Name.of_string "ping" in
  let local_versions =
    Method.Name.Map.singleton meth (Method.Version.Set.of_list [ 1; 2 ])
  in
  let remote_versions = [ meth, [ 1 ]; meth, [ 2 ] ] in
  (match Menu.select_common ~local_versions ~remote_versions with
   | Ok None -> print_endline "none"
   | Ok (Some menu) -> print_endline (Dyn.to_string (Menu.to_dyn menu))
   | Error method_ -> printfn "duplicate: %s" (Method.Name.to_string method_)
   | exception Code_error.E e -> printfn "Code_error: %s" e.message);
  [%expect {| duplicate: ping |}]
;;

let%expect_test "call method with matching versions" =
  let decl = simple_request ~method_:(Method.Name.of_string "double") Conv.int Conv.int in
  let handler =
    let rpc = Handler.create ~on_init () in
    let () =
      let cb _ x =
        if x = 0
        then
          raise
            (Response.Error.E
               (Response.Error.create ~kind:Invalid_request ~message:"0 not allowed" ()))
        else Fiber.return (x + x)
      in
      Handler.implement_request rpc (Decl.Both.Request.callee decl) cb
    in
    rpc
  in
  let witness = Decl.Both.Request.caller decl in
  let client client =
    printfn "client: sending request";
    let* resp = request_exn client witness 5 in
    (match resp with
     | Error _ -> assert false
     | Ok s -> printfn "client: result %d" s);
    printfn "client: sending invalid request";
    let* resp = request_exn client witness 0 in
    (match resp with
     | Error e -> printfn "client: error %s" e.message
     | Ok _ -> assert false);
    Fiber.return ()
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  test ~init ~client ~handler ~private_menu:[ Request witness ] ();
  [%expect
    {|
    client: sending request
    client: result 10
    client: sending invalid request
    client: error 0 not allowed
    server: finished. |}]
;;

let%expect_test "call method with no matching versions" =
  let decl = simple_request ~method_:(Method.Name.of_string "double") Conv.int Conv.int in
  let handler =
    let rpc = Handler.create ~on_init () in
    let () =
      let cb _ x = Fiber.return (x + x) in
      Handler.implement_request rpc (Decl.Both.Request.callee decl) cb
    in
    rpc
  in
  let client client =
    printfn "client: preparing request";
    let* resp = Client.Versioned.prepare_request client (Decl.Both.Request.caller decl) in
    (match resp with
     | Error e -> printfn "client: error %s" (Dune_rpc.Version_error.message e)
     | Ok _ -> assert false);
    Fiber.return ()
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let decl' =
    simple_request ~method_:(Method.Name.of_string "double") ~version:2 Conv.int Conv.int
  in
  test
    ~init
    ~client
    ~handler
    ~private_menu:[ Request (Decl.Both.Request.caller decl') ]
    ();
  [%expect
    {|
    client: preparing request
    client: error remote and local have no common version for method
    server: finished. |}]
;;

module Add = struct
  type req =
    { x : int
    ; y : int
    ; others : int list
    }

  type resp =
    | No_others of int
    | With_others of
        { xy : int
        ; all : int
        }

  let method_ = Method.Name.of_string "add"

  let v1_rpc =
    Decl.Spec.Request.create
      ~method_
      ~version:1
      ~req:(Conv.pair Conv.int Conv.int)
      ~resp:Conv.int
  ;;

  let v2_rpc =
    let req =
      let open Conv in
      record
        (Record.make (fun x y others -> { x; y; others })
         |> Record.field "x" (required int) ~get:(fun { x; _ } -> x)
         |> Record.field "y" (required int) ~get:(fun { y; _ } -> y)
         |> Record.field "others" (required (list int)) ~get:(fun { others; _ } -> others)
         |> Record.finish)
    in
    let resp =
      let open Conv in
      let no_others = constr "no_others" int (fun x -> No_others x) in
      let with_others =
        constr "with_others" (pair int int) (fun (xy, all) -> With_others { xy; all })
      in
      sum
        [ econstr no_others; econstr with_others ]
        (function
          | No_others x -> case x no_others
          | With_others { xy; all } -> case (xy, all) with_others)
    in
    Decl.Spec.Request.create ~method_ ~version:2 ~req ~resp
  ;;
end

let add_v1_only = Decl.Both.Request.singleton Add.v1_rpc

let add_v1_v2 =
  Decl.Both.Request.singleton Add.v1_rpc
  |> Decl.Both.Request.map_req
       ~upgrade:(fun (x, y) -> { Add.x; y; others = [] })
       ~downgrade:(fun { Add.x; y; others = _ } -> x, y)
  |> Decl.Both.Request.map_resp
       ~upgrade:(fun x -> Add.No_others x)
       ~downgrade:(function
         | Add.No_others x -> x
         | With_others { xy; all = _ } -> xy)
  |> Decl.Both.Request.add Add.v2_rpc
;;

let%expect_test "client is newer than server" =
  let handler =
    let rpc = Handler.create ~on_init () in
    let () =
      let cb _ (x, y) = Fiber.return (x + y) in
      Handler.implement_request rpc (Decl.Both.Request.callee add_v1_only) cb
    in
    rpc
  in
  let client client =
    printfn "client: sending request";
    let+ resp =
      request_exn
        client
        (Decl.Both.Request.caller add_v1_v2)
        { x = 10; y = 15; others = [ -25 ] }
    in
    match resp with
    | Error _ -> assert false
    | Ok (With_others _) -> assert false
    | Ok (No_others x) -> printfn "client: %d" x
  in
  let init =
    { Initialize.Request.dune_version = 1, 9
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  test
    ~private_menu:[ Request (Decl.Both.Request.caller add_v1_v2) ]
    ~init
    ~client
    ~handler
    ();
  [%expect
    {|
    client: sending request
    client: 25
    server: finished. |}]
;;

let%expect_test "client is older than server" =
  let handler =
    let rpc = Handler.create ~on_init () in
    let () =
      let cb _ { Add.x; y; others } =
        match others with
        | [] -> Fiber.return (Add.No_others (x + y))
        | _ :: _ -> assert false
      in
      Handler.implement_request rpc (Decl.Both.Request.callee add_v1_v2) cb
    in
    rpc
  in
  let client client =
    printfn "client: sending request";
    let+ resp = request_exn client (Decl.Both.Request.caller add_v1_only) (20, 30) in
    match resp with
    | Error _ -> assert false
    | Ok x -> printfn "client: %d" x
  in
  let init =
    { Initialize.Request.dune_version = 1, 9
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  test
    ~private_menu:[ Request (Decl.Both.Request.caller add_v1_only) ]
    ~init
    ~client
    ~handler
    ();
  [%expect
    {|
    client: sending request
    client: 50
    server: finished. |}]
;;

let%expect_test "server to client request" =
  let decl = simple_request ~method_:(Method.Name.of_string "double") Conv.int Conv.int in
  let client_finish = Fiber.Ivar.create () in
  let pool = Fiber.Pool.create () in
  let on_upgrade session _menu =
    let witness = Decl.Both.Request.caller decl in
    let* () =
      Fiber.Pool.task pool ~f:(fun () ->
        let* () = Fiber.Pool.close pool in
        print_endline "server: sending request to client";
        let+ res =
          Session.request session witness (Dune_rpc.Id.make (Csexp.Atom "test")) 10
        in
        Printf.printf "client: received response %d\n" res)
    in
    Fiber.Ivar.fill client_finish ()
  in
  let handler = Handler.create ~on_init ~on_upgrade () in
  Handler.declare_request handler (Decl.Both.Request.caller decl);
  let client _ =
    Fiber.fork_and_join_unit
      (fun () -> Fiber.Ivar.read client_finish)
      (fun () -> Fiber.Pool.run pool)
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  test
    ~init
    ~client
    ~handler
    ~private_menu:
      [ Handle_request
          ( Decl.Both.Request.callee decl
          , let doubler x =
              print_endline "client: received request from server";
              Fiber.return (x * 2)
            in
            doubler )
      ]
    ();
  [%expect
    {|
    server: sending request to client
    client: received request from server
    client: received response 20
    server: finished. |}]
;;

let check_wire_compatibility legacy current values =
  let encode = Conv.to_sexp in
  let decode conv sexp = Conv.of_sexp conv sexp |> Result.map ~f:(encode legacy) in
  let all f = List.for_all values ~f in
  printfn
    "same bytes: %b; old -> new: %b; new -> old: %b"
    (all (fun value ->
       String.equal
         (Csexp.to_string (encode legacy value))
         (Csexp.to_string (encode current value))))
    (all (fun value ->
       let sexp = encode legacy value in
       Poly.equal (decode current sexp) (Ok sexp)))
    (all (fun value ->
       Poly.equal (decode legacy (encode current value)) (Ok (encode legacy value))))
;;

let%expect_test "call fields preserve the flattened wire format" =
  let legacy =
    let open Conv in
    iso
      (both (field "method" (required Method.Name.sexp)) (field "params" (required sexp)))
      (fun (method_, params) -> { Call.method_; params })
      (fun { Call.method_; params } -> method_, params)
  in
  let call =
    Call.create ~method_:(Method.Name.of_string "build") ~params:(Atom "target") ()
  in
  let with_id fields = Conv.(record (both (field "id" (required int)) fields)) in
  check_wire_compatibility (with_id legacy) (with_id Call.fields) [ 42, call ];
  Conv.to_sexp (with_id Call.fields) (42, call) |> Sexp.to_string |> print_endline;
  [%expect
    {|
    same bytes: true; old -> new: true; new -> old: true
    ((id 42) (method build) (params target)) |}]
;;

let%expect_test "diagnostic record wire compatibility" =
  let legacy =
    let open Conv in
    iso
      (record
         (both
            (both
               (both
                  (field "targets" (required (list Target.sexp)))
                  (field "message" (required (Pp.sexp User_message.Style.sexp))))
               (both
                  (field "loc" (optional Loc.sexp))
                  (field
                     "severity"
                     (optional (enum [ "error", Diagnostic.Error; "warning", Warning ])))))
            (both
               (both
                  (field "promotion" (required (list Diagnostic.Promotion.sexp)))
                  (field "directory" (optional string)))
               (both
                  (field "id" (required Diagnostic.Id.sexp))
                  (field "related" (required (list Diagnostic.Related.sexp)))))))
      (fun (((targets, message), (loc, severity)), ((promotion, directory), (id, related))) ->
         { Diagnostic.targets; message; loc; severity; promotion; directory; id; related })
      (fun { Diagnostic.targets
           ; message
           ; loc
           ; severity
           ; promotion
           ; directory
           ; id
           ; related
           } ->
         ((targets, message), (loc, severity)), ((promotion, directory), (id, related)))
  in
  let start =
    { Lexing.pos_fname = "source.ml"; pos_lnum = 2; pos_bol = 10; pos_cnum = 12 }
  in
  let loc = { Loc.start; stop = { start with pos_cnum = 18 } } in
  let message = Pp.tag User_message.Style.Error (Pp.verbatim "a styled message") in
  let values =
    List.concat_map [ None; Some loc ] ~f:(fun location ->
      List.concat_map [ None; Some Diagnostic.Error; Some Warning ] ~f:(fun severity ->
        List.map [ None; Some "directory" ] ~f:(fun directory ->
          { Diagnostic.targets = [ Target.Path "target"; Alias "all" ]
          ; message
          ; loc = location
          ; severity
          ; promotion =
              [ { Diagnostic.Promotion.in_build = "build"; in_source = "source" } ]
          ; directory
          ; id = Diagnostic.Id.create 42
          ; related = [ { Diagnostic.Related.loc; message } ]
          })))
  in
  check_wire_compatibility legacy Diagnostic.sexp values;
  [%expect {| same bytes: true; old -> new: true; new -> old: true |}]
;;

let%expect_test "exported record wire formats" =
  let check conv value =
    let sexp = Conv.to_sexp conv value in
    print_endline (Sexp.to_string sexp);
    printfn "round trip: %b" (Poly.equal (Conv.of_sexp conv sexp) (Ok value))
  in
  let start = { Lexing.pos_fname = "a.ml"; pos_lnum = 2; pos_bol = 10; pos_cnum = 12 } in
  let loc =
    { Loc.start
    ; stop = { Lexing.pos_fname = "b.ml"; pos_lnum = 3; pos_bol = 20; pos_cnum = 25 }
    }
  in
  check Loc.sexp loc;
  [%expect
    {|
    ((start ((pos_bol 10) (pos_cnum 12) (pos_fname a.ml) (pos_lnum 2))) (stop ((pos_bol 20) (pos_cnum 25) (pos_fname b.ml) (pos_lnum 3))))
    round trip: true |}];
  check
    Diagnostic.Promotion.sexp
    { Diagnostic.Promotion.in_build = "_build/a"; in_source = "a" };
  [%expect
    {|
    ((in_build _build/a) (in_source a))
    round trip: true |}];
  check
    Diagnostic.Related.sexp
    { Diagnostic.Related.loc
    ; message = Pp.tag User_message.Style.Hint (Pp.verbatim "hint")
    };
  [%expect
    {|
    ((loc ((start ((pos_bol 10) (pos_cnum 12) (pos_fname a.ml) (pos_lnum 2))) (stop ((pos_bol 20) (pos_cnum 25) (pos_fname b.ml) (pos_lnum 3))))) (message (Tag ((Hint ()) (Verbatim hint)))))
    round trip: true |}];
  List.iter [ None; Some (Sexp.Atom "payload") ] ~f:(fun payload ->
    check Message.sexp { Message.payload; message = "message" });
  [%expect
    {|
    ((message message))
    round trip: true
    ((message message) (payload payload))
    round trip: true |}];
  let id = Job.Id.create 42 in
  check
    Job.Event.sexp
    (Job.Event.Start
       { Job.id
       ; pid = 123
       ; description = Pp.tag () (Pp.verbatim "job")
       ; started_at = 1.5
       });
  check Job.Event.sexp (Job.Event.Stop id);
  [%expect
    {|
    (Start ((description (Tag (Verbatim job))) (id 42) (pid 123) (started_at 1.5)))
    round trip: true
    (Stop 42)
    round trip: true |}];
  List.iter
    [ Files_to_promote.All; These []; These [ Stdune.Path.Source.of_string "a" ] ]
    ~f:(fun files ->
      List.iter [ Promote_targets.Matching.Exact; Prefix ] ~f:(fun matching ->
        check Promote_targets.sexp { Promote_targets.files; matching }));
  [%expect
    {|
    ((files (All ())) (matching exact))
    round trip: true
    ((files (All ())) (matching prefix))
    round trip: true
    ((files (These ())) (matching exact))
    round trip: true
    ((files (These ())) (matching prefix))
    round trip: true
    ((files (These (a))) (matching exact))
    round trip: true
    ((files (These (a))) (matching prefix))
    round trip: true
    |}];
  List.iter [ `Eager; `Passive; `None ] ~f:(fun watch_mode ->
    check
      Server_info.sexp
      { Server_info.watch_mode
      ; concurrency = 8
      ; auto_promote = true
      ; stop_on_first_error = false
      ; contexts =
          [ { Server_info.Context.name = "default"; profile = "dev" }
          ; { Server_info.Context.name = "release"; profile = "release" }
          ]
      ; clients = [ "monitor_cmd"; "ocamllsp" ]
      });
  [%expect
    {|
    ((auto_promote true) (clients (monitor_cmd ocamllsp)) (concurrency 8) (contexts (((name default) (profile dev)) ((name release) (profile release)))) (stop_on_first_error false) (watch_mode eager))
    round trip: true
    ((auto_promote true) (clients (monitor_cmd ocamllsp)) (concurrency 8) (contexts (((name default) (profile dev)) ((name release) (profile release)))) (stop_on_first_error false) (watch_mode passive))
    round trip: true
    ((auto_promote true) (clients (monitor_cmd ocamllsp)) (concurrency 8) (contexts (((name default) (profile dev)) ((name release) (profile release)))) (stop_on_first_error false) (watch_mode none))
    round trip: true |}]
;;

let%expect_test "RPC protocol record wire formats" =
  let check conv value =
    let sexp = Conv.to_sexp conv value in
    print_endline (Sexp.to_string sexp);
    printfn "round trip: %b" (Poly.equal (Conv.of_sexp conv sexp) (Ok value))
  in
  let response = Conv.record Response.fields in
  let id = Id.make (Atom "request") in
  List.iter [ Response.Error.Invalid_request; Code_error ] ~f:(fun kind ->
    List.iter [ None; Some (Sexp.Atom "payload") ] ~f:(fun payload ->
      check response (id, Error { Response.Error.kind; payload; message = "message" })));
  [%expect
    {|
    ((id request) (result (error ((kind Invalid_request) (message message)))))
    round trip: true
    ((id request) (result (error ((kind Invalid_request) (message message) (payload payload)))))
    round trip: true
    ((id request) (result (error ((kind Code_error) (message message)))))
    round trip: true
    ((id request) (result (error ((kind Code_error) (message message) (payload payload)))))
    round trip: true |}];
  let request = { Initialize.Request.dune_version = 3, 0; protocol_version = 0; id } in
  let call = Initialize.Request.to_call request in
  Conv.to_sexp (Conv.record Call.fields) call |> Sexp.to_string |> print_endline;
  printfn "round trip: %b" (Poly.equal (Initialize.Request.of_call call) (Ok request));
  [%expect
    {|
    ((method initialize) (params ((dune_version (3 0)) (id request) (protocol_version 0))))
    round trip: true |}];
  let module Initialize_response = Procedures.Public.Action_plugin.Initialize_response in
  check Initialize_response.conv { Initialize_response.root = "/sandbox/default" };
  [%expect
    {|
    ((root /sandbox/default))
    round trip: true |}]
;;

let%expect_test "Registry.Dune.of_file returns Error on invalid where address" =
  let file =
    { Registry.File.path = "bad"
    ; contents = "((3:pid3:123)(4:root7:project)(5:where11:bogus:a=bar))"
    }
  in
  let result =
    match Registry.Dune.of_file file with
    | Ok _ -> "Ok"
    | Error (Registry.Dune.Of_sexp _) -> "Error (Of_sexp)"
    | Error (Csexp _) -> "Error (Csexp)"
    | exception Where.E (Invalid_where msg) -> "raised Invalid_where: " ^ msg
    | exception exn -> "raised " ^ Printexc.to_string exn
  in
  print_endline result;
  [%expect {| Error (Of_sexp) |}]
;;

let%expect_test "format and add request wire formats" =
  let check_req proc ~version value =
    let caller = Decl.Both.Request.caller proc in
    let callee = Decl.Both.Request.callee proc in
    let { Decl.Description.method_; _ } =
      Nonempty_list.hd (Decl.Caller.Request.descriptions caller)
    in
    let menu =
      match Menu.of_list [ method_, version ] with
      | Ok m -> m
      | Error _ -> Code_error.raise "unexpected duplicate" []
    in
    let staged =
      match Decl.Caller.Request.prepare caller menu with
      | Ok s -> s
      | Error e -> raise (Version_error.E e)
    in
    let module V = Versioned.Make (Fiber) in
    let received = ref None in
    let exception Stop in
    let b = V.Builder.create () in
    V.Builder.implement_request b callee (fun () req ->
      received := Some req;
      raise Stop);
    let handler = V.Builder.to_handler b ~menu in
    let ({ Call.params = sexp; _ } as call) = staged.encode_req value in
    print_endline (Sexp.to_string sexp);
    (match
       Scheduler.run
         (Scheduler.create ())
         (V.Handler.handle_request handler () (Id.make (Atom "1"), call))
     with
     | (_ : Response.t) -> ()
     | exception Stop -> ());
    printfn "round trip: %b" (Poly.equal !received (Some value))
  in
  check_req Procedures.Public.format_dune_file ~version:1 ("dune", `Contents "contents");
  [%expect
    {|
    ((contents contents) (path dune))
    round trip: true |}];
  check_req add_v1_v2 ~version:2 { Add.x = 2; y = 7; others = [ -1; 3 ] };
  [%expect
    {|
    ((others (-1 3)) (x 2) (y 7))
    round trip: true |}]
;;

let%expect_test "V1 diagnostic record wire format" =
  let start = { Lexing.pos_fname = "a.ml"; pos_lnum = 2; pos_bol = 10; pos_cnum = 12 } in
  let loc = { Loc.start; stop = { start with pos_cnum = 18 } } in
  let message = Pp.tag (User_message.Style.Ansi_styles []) (Pp.verbatim "message") in
  let minimal =
    { Diagnostic.id = Diagnostic.Id.create 7
    ; message
    ; targets = []
    ; loc = None
    ; severity = None
    ; promotion = []
    ; directory = None
    ; related = []
    }
  in
  let full =
    { minimal with
      targets = [ Target.Alias "all" ]
    ; loc = Some loc
    ; severity = Some Warning
    ; promotion = [ { Diagnostic.Promotion.in_build = "build"; in_source = "source" } ]
    ; directory = Some "dir"
    ; related = [ { Diagnostic.Related.loc; message } ]
    }
  in
  let menu =
    match Menu.of_list [ Method.Name.of_string "diagnostics", 1 ] with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let staged =
    match
      Decl.Caller.Request.prepare
        (Decl.Both.Request.caller Procedures.Public.diagnostics)
        menu
    with
    | Ok s -> s
    | Error e -> raise (Version_error.E e)
  in
  let module V = Versioned.Make (Fiber) in
  List.iter [ minimal; full ] ~f:(fun diagnostic ->
    let value = [ diagnostic ] in
    let b = V.Builder.create () in
    V.Builder.implement_request
      b
      (Decl.Both.Request.callee Procedures.Public.diagnostics)
      (fun () () -> Fiber.return value);
    let handler = V.Builder.to_handler b ~menu in
    let sexp =
      match
        Scheduler.run
          (Scheduler.create ())
          (V.Handler.handle_request
             handler
             ()
             ( Id.make (Atom "1")
             , { Call.method_ = Method.Name.of_string "diagnostics"; params = List [] } ))
      with
      | Ok s -> s
      | Error e -> raise (Response.Error.E e)
    in
    print_endline (Sexp.to_string sexp);
    let decoded = staged.decode_resp sexp in
    printfn "round trip: %b" (Poly.equal decoded (Ok value)));
  [%expect
    {|
    (((id 7) (message (Tag (Verbatim message))) (promotion ()) (related ()) (targets ())))
    round trip: true
    (((directory dir) (id 7) (loc ((start ((pos_bol 10) (pos_cnum 12) (pos_fname a.ml) (pos_lnum 2))) (stop ((pos_bol 10) (pos_cnum 18) (pos_fname a.ml) (pos_lnum 2))))) (message (Tag (Verbatim message))) (promotion (((in_build build) (in_source source)))) (related (((loc ((start ((pos_bol 10) (pos_cnum 12) (pos_fname a.ml) (pos_lnum 2))) (stop ((pos_bol 10) (pos_cnum 18) (pos_fname a.ml) (pos_lnum 2))))) (message (Tag (Verbatim message)))))) (severity warning) (targets ((Alias all)))))
    round trip: true |}]
;;

let%expect_test "V1 diagnostic upgrade preserves untagged style without dimming" =
  let start = { Lexing.pos_fname = "a.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 } in
  let loc = { Loc.start; stop = start } in
  let message = Pp.tag User_message.Style.Error (Pp.verbatim "boom") in
  let diag =
    { Diagnostic.id = Diagnostic.Id.create 1
    ; message
    ; targets = []
    ; loc = Some loc
    ; severity = Some Error
    ; promotion = []
    ; directory = None
    ; related = [ { Diagnostic.Related.loc; message } ]
    }
  in
  let print_pp pp =
    Pp.to_dyn Stdune.User_message.Style.to_dyn pp |> Dyn.to_string |> print_endline
  in
  let menu =
    match Menu.of_list [ Method.Name.of_string "diagnostics", 1 ] with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let staged =
    match
      Decl.Caller.Request.prepare
        (Decl.Both.Request.caller Procedures.Public.diagnostics)
        menu
    with
    | Ok s -> s
    | Error e -> raise (Version_error.E e)
  in
  let module V = Versioned.Make (Fiber) in
  let b = V.Builder.create () in
  V.Builder.implement_request
    b
    (Decl.Both.Request.callee Procedures.Public.diagnostics)
    (fun () () -> Fiber.return [ diag ]);
  let handler = V.Builder.to_handler b ~menu in
  let sexp =
    match
      Scheduler.run
        (Scheduler.create ())
        (V.Handler.handle_request
           handler
           ()
           ( Id.make (Atom "1")
           , { Call.method_ = Method.Name.of_string "diagnostics"; params = List [] } ))
    with
    | Ok s -> s
    | Error e -> raise (Response.Error.E e)
  in
  (match staged.decode_resp sexp with
   | Error _ -> print_endline "error"
   | Ok [ upgraded ] ->
     print_pp upgraded.message;
     List.iter upgraded.related ~f:(fun (r : Diagnostic.Related.t) -> print_pp r.message)
   | Ok _ -> print_endline "unexpected");
  [%expect
    {|
    Tag (Ansi_styles [], Verbatim "boom")
    Tag (Ansi_styles [], Verbatim "boom")
    |}]
;;

let%expect_test "public client can invoke build request without private menu" =
  let handler =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request
      rpc
      (Decl.Both.Request.callee Procedures.Public.build)
      (fun _ targets ->
         match targets with
         | [ "ok" ] -> Fiber.return Build_outcome_with_diagnostics.Success
         | _ ->
           let err =
             Compound_user_error.make
               ~main:(Stdune.User_message.make [ Pp.text "failed" ])
               ~related:[]
           in
           Fiber.return (Build_outcome_with_diagnostics.Failure [ err ]));
    rpc
  in
  let client client =
    let call targets =
      let+ resp = request_exn client Public.Request.build targets in
      match resp with
      | Error e -> printfn "rpc error: %s" e.message
      | Ok Success -> printfn "build %s: success" (String.concat ~sep:" " targets)
      | Ok (Failure errs) ->
        printfn
          "build %s: failure (%d)"
          (String.concat ~sep:" " targets)
          (List.length errs)
    in
    let* () = call [ "ok" ] in
    call [ "bad" ]
  in
  let init = init ~version:(3, 0) () in
  test ~init ~client ~handler ();
  [%expect
    {|
    build ok: success
    build bad: failure (1)
    server: finished. |}]
;;

let%expect_test "Rpc.Client reports Connection_dead when writing to a closed session" =
  let config =
    { Dune_scheduler.Scheduler.Config.concurrency = 1
    ; print_ctrl_c_warning = false
    ; watch_exclusions = []
    }
  in
  let result =
    Dune_scheduler.Scheduler.Run.go config ~timeout:(Time.Span.of_secs 5.0) (fun () ->
      let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      let client_session =
        Rpc.Csexp_rpc.Session.of_fd (Fd.unsafe_of_unix_file_descr fd1)
      in
      let server_session =
        Rpc.Csexp_rpc.Session.of_fd (Fd.unsafe_of_unix_file_descr fd2)
      in
      let handler =
        let rpc = Handler.create ~on_init () in
        Handler.implement_request
          rpc
          (Decl.Both.Request.callee Procedures.Public.ping)
          (fun _ () -> Fiber.return ());
        rpc
      in
      let sessions = Fiber.Stream.In.of_list [ server_session ] in
      let client_f () =
        Rpc.Client.connect
          client_session
          (init ~version:(3, 0) ())
          ~f:(fun client ->
            let* ping = Rpc.Client.Versioned.prepare_request client Public.Request.ping in
            let ping =
              match ping with
              | Ok p -> p
              | Error e -> raise (Version_error.E e)
            in
            let+ (), res =
              Fiber.fork_and_join
                (fun () -> Rpc.Csexp_rpc.Session.close client_session)
                (fun () ->
                   Fiber.collect_errors (fun () -> Rpc.Client.request client ping ()))
            in
            match res with
            | Ok (Ok ()) -> "Ok"
            | Ok (Error { Response.Error.kind = Connection_dead; _ }) -> "Connection_dead"
            | Ok (Error e) -> "Rpc_error: " ^ e.message
            | Error
                ({ Exn_with_backtrace.exn = Dune_util.Report_error.Already_reported; _ }
                :: _) -> "Already_reported"
            | Error
                ({ Exn_with_backtrace.exn = Response.Error.E { kind = Connection_dead; _ }
                 ; _
                 }
                :: _) -> "raised Connection_dead"
            | Error ({ Exn_with_backtrace.exn; _ } :: _) -> Printexc.to_string exn
            | Error [] -> "unknown")
      in
      let+ (), res =
        Fiber.fork_and_join
          (fun () -> Rpc.Server.serve sessions (Rpc.Server.make handler))
          client_f
      in
      res)
  in
  print_endline result;
  [%expect {| Connection_dead |}]
;;

let%expect_test "Response.Error.sexp handles Connection_dead" =
  let response = Conv.record Response.fields in
  let id = Id.make (Atom "request") in
  let error =
    Response.Error.create
      ~kind:Connection_dead
      ~message:"upstream connection dead"
      ~payload:(Sexp.Atom "details")
      ()
  in
  (match Conv.to_sexp response (id, Error error) with
   | sexp ->
     print_endline (Sexp.to_string sexp);
     (match Conv.of_sexp response sexp with
      | Ok (_, Error decoded) ->
        print_endline (Dyn.to_string (Response.Error.to_dyn decoded))
      | Ok (_, Ok _) -> print_endline "unexpected ok"
      | Error err -> print_endline (Dyn.to_string (Conv.dyn_of_error err)))
   | exception Code_error.E e -> printfn "raised Code_error: %s" e.message);
  [%expect
    {|
    ((id request) (result (error ((kind Code_error) (message "upstream connection dead") (payload details)))))
    { payload = Some "details"
    ; message = "upstream connection dead"
    ; kind = Code_error
    }
    |}]
;;

let%expect_test "server request handler raising Connection_dead" =
  let decl = simple_request ~method_:(Method.Name.of_string "double") Conv.int Conv.int in
  let handler =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc (Decl.Both.Request.callee decl) (fun _ x ->
      if x = 0
      then
        raise
          (Response.Error.E
             (Response.Error.create
                ~kind:Connection_dead
                ~message:"upstream connection dead"
                ()))
      else Fiber.return (x + x));
    rpc
  in
  let witness = Decl.Both.Request.caller decl in
  let client client =
    let call n =
      let+ resp = Fiber.collect_errors (fun () -> request_exn client witness n) in
      match resp with
      | Ok (Ok v) -> printfn "client: call %d -> Ok %d" n v
      | Ok (Error e) ->
        printfn "client: call %d -> Error %s" n (Dyn.to_string (Response.Error.to_dyn e))
      | Error [ { Exn_with_backtrace.exn = Response.Error.E e; _ } ] ->
        printfn "client: call %d -> Raised %s" n (Dyn.to_string (Response.Error.to_dyn e))
      | Error exns ->
        printfn
          "client: call %d -> Exns %s"
          n
          (Dyn.to_string (Dyn.list Exn_with_backtrace.to_dyn exns))
    in
    let* () = call 0 in
    call 5
  in
  let init = init () in
  test ~init ~client ~handler ~private_menu:[ Request witness ] ();
  [%expect
    {|
    client: call 0 -> Error { payload = None; message = "upstream connection dead"; kind = Code_error }
    client: call 5 -> Ok 10
    server: finished.
    |}]
;;

let%expect_test "client request handler raising Connection_dead" =
  let decl = simple_request ~method_:(Method.Name.of_string "double") Conv.int Conv.int in
  let client_finish = Fiber.Ivar.create () in
  let pool = Fiber.Pool.create () in
  let on_upgrade session _menu =
    let witness = Decl.Both.Request.caller decl in
    let* () =
      Fiber.Pool.task pool ~f:(fun () ->
        let* () = Fiber.Pool.close pool in
        let call id_name n =
          let+ res =
            Fiber.collect_errors (fun () ->
              Session.request session witness (Id.make (Atom id_name)) n)
          in
          match res with
          | Ok v -> printfn "server: call %d -> Ok %d" n v
          | Error [ { Exn_with_backtrace.exn = Response.Error.E e; _ } ] ->
            printfn
              "server: call %d -> Error %s"
              n
              (Dyn.to_string (Response.Error.to_dyn e))
          | Error exns ->
            printfn
              "server: call %d -> Exns %s"
              n
              (Dyn.to_string (Dyn.list Exn_with_backtrace.to_dyn exns))
        in
        let* () = call "req-1" 0 in
        call "req-2" 5)
    in
    Fiber.Ivar.fill client_finish ()
  in
  let handler = Handler.create ~on_init ~on_upgrade () in
  Handler.declare_request handler (Decl.Both.Request.caller decl);
  let client _ =
    Fiber.fork_and_join_unit
      (fun () -> Fiber.Ivar.read client_finish)
      (fun () -> Fiber.Pool.run pool)
  in
  let init = init () in
  test
    ~init
    ~client
    ~handler
    ~private_menu:
      [ Handle_request
          ( Decl.Both.Request.callee decl
          , fun x ->
              if x = 0
              then
                raise
                  (Response.Error.E
                     (Response.Error.create
                        ~kind:Connection_dead
                        ~message:"upstream connection dead"
                        ()))
              else Fiber.return (x * 2) )
      ]
    ();
  [%expect
    {|
    server: call 0 -> Error { payload = None; message = "upstream connection dead"; kind = Code_error }
    server: call 5 -> Ok 10
    server: finished.
    |}]
;;

let%expect_test "Versioned prepare_request and prepare_notification with multiple decls" =
  let module V = Dune_rpc.Versioned.Make (Rpc.Private.Fiber) in
  let make_notif ~method_ ~version =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string method_)
      ~version
      ~payload:Conv.unit
    |> Decl.Caller.Notification.singleton
  in
  let req_v1 =
    simple_request
      ~method_:(Method.Name.of_string "multi-req")
      ~version:1
      Conv.int
      Conv.int
    |> Decl.Both.Request.caller
  in
  let req_v2 =
    simple_request
      ~method_:(Method.Name.of_string "multi-req")
      ~version:2
      Conv.int
      Conv.int
    |> Decl.Both.Request.caller
  in
  let notif_v1 = make_notif ~method_:"multi-notif" ~version:1 in
  let notif_v2 = make_notif ~method_:"multi-notif" ~version:2 in
  let builder = V.Builder.create () in
  V.Builder.declare_request builder req_v1;
  V.Builder.declare_request builder req_v2;
  V.Builder.declare_notification builder notif_v1;
  V.Builder.declare_notification builder notif_v2;
  let show_prepare label f =
    let result =
      match f () with
      | Ok _ -> "Ok"
      | Error e -> "Error: " ^ Version_error.message e
      | exception Code_error.E e -> "Code_error: " ^ e.message
    in
    printfn "%s: %s" label result
  in
  let menu =
    match
      Menu.of_list
        [ Method.Name.of_string "multi-req", 2; Method.Name.of_string "multi-notif", 2 ]
    with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let handler = V.Builder.to_handler builder ~menu in
  show_prepare "req v1 (menu=2)" (fun () -> V.Handler.prepare_request handler req_v1);
  show_prepare "req v2 (menu=2)" (fun () -> V.Handler.prepare_request handler req_v2);
  show_prepare "notif v1 (menu=2)" (fun () ->
    V.Handler.prepare_notification handler notif_v1);
  show_prepare "notif v2 (menu=2)" (fun () ->
    V.Handler.prepare_notification handler notif_v2);
  let bad_menu =
    match Menu.of_list [ Method.Name.of_string "multi-req", 99 ] with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let bad_handler = V.Builder.to_handler builder ~menu:bad_menu in
  show_prepare "req v1 (menu=99)" (fun () -> V.Handler.prepare_request bad_handler req_v1);
  [%expect
    {|
    req v1 (menu=2): Error: remote and local have no common version for method
    req v2 (menu=2): Ok
    notif v1 (menu=2): Error: remote and local have no common version for method
    notif v2 (menu=2): Ok
    req v1 (menu=99): Code_error: bug with version negotiation; selected bad method version
    |}]
;;

let%expect_test "Versioned.Builder registration invariants" =
  let module V = Dune_rpc.Versioned.Make (Rpc.Private.Fiber) in
  let make_notif ~method_ ~version ~payload =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string method_)
      ~version
      ~payload
    |> Decl.Both.Notification.singleton
  in
  let check label f =
    let result =
      match f () with
      | () -> "ok"
      | exception Code_error.E e -> "Code_error: " ^ e.message
    in
    printfn "%s: %s" label result
  in
  check "declare then implement request (distinct decls)" (fun () ->
    let b = V.Builder.create () in
    let d1 =
      simple_request ~method_:(Method.Name.of_string "m") ~version:1 Conv.unit Conv.unit
    in
    let d2 =
      simple_request ~method_:(Method.Name.of_string "m") ~version:2 Conv.unit Conv.unit
    in
    V.Builder.declare_request b (Decl.Both.Request.caller d1);
    V.Builder.implement_request b (Decl.Both.Request.callee d2) (fun () () ->
      Fiber.return ());
    printfn "  registered count=%d" (List.length (V.Builder.registered_procedures b)));
  check "declare then implement notification (distinct decls)" (fun () ->
    let b = V.Builder.create () in
    let d1 = make_notif ~method_:"m" ~version:1 ~payload:Conv.unit in
    let d2 = make_notif ~method_:"m" ~version:2 ~payload:Conv.unit in
    V.Builder.declare_notification b (Decl.Both.Notification.caller d1);
    V.Builder.implement_notification b (Decl.Both.Notification.callee d2) (fun () () ->
      Fiber.return ());
    printfn "  registered count=%d" (List.length (V.Builder.registered_procedures b)));
  check "declare request then declare notification (same name)" (fun () ->
    let b = V.Builder.create () in
    let r =
      simple_request ~method_:(Method.Name.of_string "m") ~version:1 Conv.unit Conv.unit
    in
    let n = make_notif ~method_:"m" ~version:1 ~payload:Conv.unit in
    V.Builder.declare_request b (Decl.Both.Request.caller r);
    V.Builder.declare_notification b (Decl.Both.Notification.caller n);
    printfn "  registered count=%d" (List.length (V.Builder.registered_procedures b)));
  check "implement notification then declare request (same name)" (fun () ->
    let b = V.Builder.create () in
    let n = make_notif ~method_:"m" ~version:1 ~payload:Conv.unit in
    let r =
      simple_request ~method_:(Method.Name.of_string "m") ~version:1 Conv.unit Conv.unit
    in
    V.Builder.implement_notification b (Decl.Both.Notification.callee n) (fun () () ->
      Fiber.return ());
    V.Builder.declare_request b (Decl.Both.Request.caller r));
  check "conflicting declared request shape (distinct decls)" (fun () ->
    let b = V.Builder.create () in
    let d1 =
      simple_request ~method_:(Method.Name.of_string "m") ~version:1 Conv.unit Conv.unit
    in
    let d2 =
      simple_request ~method_:(Method.Name.of_string "m") ~version:1 Conv.unit Conv.int
    in
    V.Builder.declare_request b (Decl.Both.Request.caller d1);
    V.Builder.declare_request b (Decl.Both.Request.caller d2));
  check "conflicting declared notification shape (distinct decls)" (fun () ->
    let b = V.Builder.create () in
    let d1 = make_notif ~method_:"m" ~version:1 ~payload:Conv.unit in
    let d2 = make_notif ~method_:"m" ~version:1 ~payload:Conv.int in
    V.Builder.declare_notification b (Decl.Both.Notification.caller d1);
    V.Builder.declare_notification b (Decl.Both.Notification.caller d2));
  check "duplicate implemented request generation" (fun () ->
    let b = V.Builder.create () in
    let d1 =
      simple_request ~method_:(Method.Name.of_string "m") ~version:1 Conv.unit Conv.unit
    in
    V.Builder.implement_request b (Decl.Both.Request.callee d1) (fun () () ->
      Fiber.return ());
    V.Builder.implement_request b (Decl.Both.Request.callee d1) (fun () () ->
      Fiber.return ()));
  [%expect
    {|
    declare then implement request (distinct decls): Code_error: attempted to implement and declare method
    declare then implement notification (distinct decls): Code_error: attempted to implement and declare method
    declare request then declare notification (same name): Code_error: attempted to register method as both request and notification
    implement notification then declare request (same name): Code_error: attempted to register method as both request and notification
    conflicting declared request shape (distinct decls): Code_error: conflicting wire shapes for declared RPC method
    conflicting declared notification shape (distinct decls): Code_error: conflicting wire shapes for declared RPC method
    duplicate implemented request generation: Code_error: attempted to register duplicate generations for RPC method
    |}]
;;

let%expect_test "Builder.to_handler isolates handler from subsequent Builder mutations" =
  let module V = Versioned.Make (Fiber) in
  let method_ = Method.Name.of_string "added-after" in
  let decl = simple_request ~method_ ~version:1 Conv.unit Conv.int in
  let b = V.Builder.create () in
  let menu =
    match Menu.of_list [ method_, 1 ] with
    | Ok menu -> menu
    | Error _ -> Code_error.raise "duplicate menu entry" []
  in
  let handler = V.Builder.to_handler b ~menu in
  V.Builder.implement_request b (Decl.Both.Request.callee decl) (fun () () ->
    Fiber.return 42);
  let resp =
    Scheduler.run
      (Scheduler.create ())
      (V.Handler.handle_request
         handler
         ()
         (Id.make (Atom "1"), { Call.method_; params = List [] }))
  in
  (match resp with
   | Ok sexp -> printfn "ok: %s" (Sexp.to_string sexp)
   | Error { Response.Error.kind; message; _ } ->
     let kind =
       match kind with
       | Invalid_request -> "Invalid_request"
       | Code_error -> "Code_error"
       | Connection_dead -> "Connection_dead"
     in
     printfn "error (%s): %s" kind message);
  [%expect {| error (Invalid_request): invalid method |}]
;;

let%expect_test
    "Handler.handle_request catches Conv.to_sexp and preserves Response.Error.E"
  =
  let module V = Versioned.Make (Fiber) in
  let run_req ~method_ callee =
    let b = V.Builder.create () in
    V.Builder.implement_request b callee (fun () x -> Fiber.return x);
    let menu =
      match Menu.of_list [ method_, 1 ] with
      | Ok menu -> menu
      | Error _ -> Code_error.raise "duplicate menu entry" []
    in
    let handler = V.Builder.to_handler b ~menu in
    match
      Scheduler.run
        (Scheduler.create ())
        (V.Handler.handle_request
           handler
           ()
           (Id.make (Atom "1"), { Call.method_; params = Atom "1" }))
    with
    | Ok sexp -> printfn "ok: %s" (Sexp.to_string sexp)
    | Error { Response.Error.kind; message; _ } ->
      let kind =
        match kind with
        | Invalid_request -> "Invalid_request"
        | Code_error -> "Code_error"
        | Connection_dead -> "Connection_dead"
      in
      printfn "error (%s): %s" kind message
    | exception exn -> printfn "raised: %s" (Printexc.to_string exn)
  in
  let boom_conv = Conv.iso Conv.int Fun.id (fun _ -> failwith "conv to_sexp boom") in
  let to_sexp_method = Method.Name.of_string "to-sexp-boom" in
  let callee_to_sexp =
    Decl.Spec.Request.create
      ~method_:to_sexp_method
      ~version:1
      ~req:Conv.int
      ~resp:boom_conv
    |> Decl.Callee.Request.singleton
  in
  run_req ~method_:to_sexp_method callee_to_sexp;
  let invalid_err = Response.Error.create ~kind:Invalid_request ~message:"bad input" () in
  let resp_err_method = Method.Name.of_string "resp-err" in
  let callee_resp_err =
    Decl.Spec.Request.create
      ~method_:resp_err_method
      ~version:1
      ~req:Conv.int
      ~resp:Conv.int
    |> Decl.Callee.Request.singleton
    |> Decl.Callee.Request.map_req ~f:(fun _ -> raise (Response.Error.E invalid_err))
  in
  run_req ~method_:resp_err_method callee_resp_err;
  [%expect
    {|
    error (Code_error): Unable to encode response
    error (Invalid_request): bad input
    |}]
;;

let%expect_test
    "Server.Handler.implement_poll does not leave partial registration on error"
  =
  let handler = Handler.create ~on_init:(fun _ _ -> Fiber.return ()) () in
  let cancel_conflict =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string "cancel-poll/dup")
      ~version:1
      ~payload:Id.sexp
    |> Decl.Callee.Notification.singleton
  in
  Handler.implement_notification handler cancel_conflict (fun _ _ -> Fiber.return ());
  let poll = Decl.Callee.Poll.singleton ~name:"dup" ~version:1 ~resp:Conv.int in
  (match
     Handler.For_tests.implement_poll
       handler
       poll
       ~on_poll:(fun _ -> Fiber.return None)
       ~on_cancel:(fun _ -> Fiber.return ())
   with
   | () -> printfn "unexpected ok"
   | exception Code_error.E e -> printfn "raised: %s" e.message);
  let { Handler.requests; notifications } = Handler.registered_procedures handler in
  printfn
    "requests: %s"
    (List.map requests ~f:(fun (m, _) -> Method.Name.to_string m)
     |> String.concat ~sep:", ");
  printfn
    "notifications: %s"
    (List.map notifications ~f:(fun (m, _) -> Method.Name.to_string m)
     |> String.concat ~sep:", ");
  [%expect
    {|
    raised: attempted to register duplicate generations for RPC method
    requests:
    notifications: cancel-poll/dup
    |}]
;;
