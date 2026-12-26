open Stdune
open Fiber.O
module Dune_rpc = Dune_rpc.Private
open Dune_rpc
open Rpc.Server
open Common
open Drpc

let () = Printexc.record_backtrace false

let init ?(id = Id.make (Csexp.Atom "versioned-test-client")) () =
  { Initialize.Request.dune_version = 3, 26
  ; protocol_version = Protocol.latest_version
  ; id
  }
;;

let call_caller_exn client caller arg =
  let* staged = Client.Versioned.prepare_request client caller in
  match staged with
  | Error e -> raise (Version_error.E e)
  | Ok staged -> Client.request client staged arg
;;

let notify_caller_exn client caller arg =
  let* staged = Client.Versioned.prepare_notification client caller in
  match staged with
  | Error e -> raise (Version_error.E e)
  | Ok staged -> Client.notification client staged arg
;;

let poll_caller_exn client caller =
  let+ stream = Client.poll client caller in
  match stream with
  | Error e -> raise (Version_error.E e)
  | Ok stream -> stream
;;

(* Stable wire types for a 3-version request protocol, mirroring Babel's
   example_protocol_lib (v1 -> v2 changes query; v2 -> v3 changes response). *)
module Stable = struct
  module Query = struct
    module V1 = struct
      type t = { a : int }

      let conv =
        let open Conv in
        record
          (Record.make (fun a -> { a })
           |> Record.field "a" (required int) ~get:(fun { a } -> a)
           |> Record.finish)
      ;;
    end

    module V2 = struct
      type t =
        { a : int
        ; b : int
        }

      let conv =
        let open Conv in
        record
          (Record.make (fun a b -> { a; b })
           |> Record.field "a" (required int) ~get:(fun { a; _ } -> a)
           |> Record.field "b" (required int) ~get:(fun { b; _ } -> b)
           |> Record.finish)
      ;;

      let of_v1 ~b { V1.a } = { a; b }
      let to_v1 { a; b = _ } = { V1.a }
    end

    module Bad_v2 = struct
      (* Same field names, wrong type for [b] -> distinct wire shape. *)
      type t =
        { a : int
        ; b : string
        }

      let conv =
        let open Conv in
        record
          (Record.make (fun a b -> { a; b })
           |> Record.field "a" (required int) ~get:(fun { a; _ } -> a)
           |> Record.field "b" (required string) ~get:(fun { b; _ } -> b)
           |> Record.finish)
      ;;
    end
  end

  module Response = struct
    module V1 = struct
      type t = { z : int }

      let conv =
        let open Conv in
        record
          (Record.make (fun z -> { z })
           |> Record.field "z" (required int) ~get:(fun { z } -> z)
           |> Record.finish)
      ;;
    end

    module V2 = struct
      type t =
        { y : int
        ; z : int
        }

      let conv =
        let open Conv in
        record
          (Record.make (fun y z -> { y; z })
           |> Record.field "y" (required int) ~get:(fun { y; _ } -> y)
           |> Record.field "z" (required int) ~get:(fun { z; _ } -> z)
           |> Record.finish)
      ;;

      let of_v1 ~y { V1.z } = { y; z }
      let to_v1 { y = _; z } = { V1.z }
    end
  end
end

module Sum_rpc = struct
  let method_ = Method.Name.of_string "versioned/sum"

  let v1 =
    Decl.Spec.Request.create
      ~method_
      ~version:1
      ~req:Stable.Query.V1.conv
      ~resp:Stable.Response.V1.conv
  ;;

  let v2 =
    Decl.Spec.Request.create
      ~method_
      ~version:2
      ~req:Stable.Query.V2.conv
      ~resp:Stable.Response.V1.conv
  ;;

  let v3 =
    Decl.Spec.Request.create
      ~method_
      ~version:3
      ~req:Stable.Query.V2.conv
      ~resp:Stable.Response.V2.conv
  ;;

  let bad_v2 =
    Decl.Spec.Request.create
      ~method_
      ~version:2
      ~req:Stable.Query.Bad_v2.conv
      ~resp:Stable.Response.V1.conv
  ;;

  let callee =
    Decl.Callee.Request.singleton v1
    |> Decl.Callee.Request.map_req ~f:(Stable.Query.V2.of_v1 ~b:100)
    |> Decl.Callee.Request.add v2
    |> Decl.Callee.Request.map_resp ~f:Stable.Response.V2.to_v1
    |> Decl.Callee.Request.add v3
  ;;

  let caller =
    Decl.Caller.Request.singleton v1
    |> Decl.Caller.Request.map_req ~f:Stable.Query.V2.to_v1
    |> Decl.Caller.Request.add v2
    |> Decl.Caller.Request.map_resp ~f:(Stable.Response.V2.of_v1 ~y:(-1))
    |> Decl.Caller.Request.add v3
  ;;
end

let print_compat label res =
  match res with
  | Ok desc -> printfn "%s: Ok %s" label (Dyn.to_string (Decl.Description.to_dyn desc))
  | Error err ->
    printfn "%s: Error %s" label (Dyn.to_string (Decl.Compatibility_error.to_dyn err))
;;

let%expect_test "check_request_compatibility: matches, misses, shape mismatch, duplicates"
  =
  let open Sum_rpc in
  print_compat "all vs all" (Decl.check_request_compatibility ~caller ~callee);
  print_compat
    "v1 caller vs all callee"
    (Decl.check_request_compatibility ~caller:(Decl.Caller.Request.singleton v1) ~callee);
  print_compat
    "v2 caller vs all callee"
    (Decl.check_request_compatibility ~caller:(Decl.Caller.Request.singleton v2) ~callee);
  print_compat
    "all caller vs v1 callee"
    (Decl.check_request_compatibility ~caller ~callee:(Decl.Callee.Request.singleton v1));
  print_compat
    "v3 caller vs v1 callee"
    (Decl.check_request_compatibility
       ~caller:(Decl.Caller.Request.singleton v3)
       ~callee:(Decl.Callee.Request.singleton v1));
  print_compat
    "bad_v2 caller vs all callee"
    (Decl.check_request_compatibility
       ~caller:(Decl.Caller.Request.singleton bad_v2)
       ~callee);
  let dup_callee =
    Decl.Callee.Request.of_list [ callee; Decl.Callee.Request.singleton v3 ]
  in
  print_compat
    "all caller vs duplicate callee"
    (Decl.check_request_compatibility ~caller ~callee:dup_callee);
  [%expect
    {|
    all vs all: Ok { method_ = "versioned/sum"; version = 3 }
    v1 caller vs all callee: Ok { method_ = "versioned/sum"; version = 1 }
    v2 caller vs all callee: Ok { method_ = "versioned/sum"; version = 2 }
    all caller vs v1 callee: Ok { method_ = "versioned/sum"; version = 1 }
    v3 caller vs v1 callee: Error No_common_rpc
      { caller = [ { method_ = "versioned/sum"; version = 3 } ]
      ; callee = [ { method_ = "versioned/sum"; version = 1 } ]
      }
    bad_v2 caller vs all callee: Error Shape_mismatch
      { description = { method_ = "versioned/sum"; version = 2 }
      ; caller_shape =
          Request
            ("(Record (Fields (Field a (Required Int)) (Field b (Required String))))",
             "(Record (Fields (Field z (Required Int))))")
      ; callee_shape =
          Request
            ("(Record (Fields (Field a (Required Int)) (Field b (Required Int))))",
             "(Record (Fields (Field z (Required Int))))")
      }
    all caller vs duplicate callee: Error Duplicate_callee_rpcs [ { method_ = "versioned/sum"; version = 3 } ]
    |}]
;;

let%expect_test "callee converts: v1, v2, and v3 clients against one v3 server" =
  let open Sum_rpc in
  let make_handler () =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc callee (fun _ { Stable.Query.V2.a; b } ->
      Fiber.return { Stable.Response.V2.y = a - b; z = a + b });
    rpc
  in
  let v1_caller = Decl.Caller.Request.singleton v1 in
  let v2_caller = Decl.Caller.Request.singleton v2 in
  let v3_caller = Decl.Caller.Request.singleton v3 in
  test
    ~init:(init ())
    ~handler:(make_handler ())
    ~private_menu:[ Request v1_caller ]
    ~client:(fun client ->
      let+ resp = call_caller_exn client v1_caller { a = 5 } in
      match resp with
      | Ok { z } -> printfn "v1 client got z=%d (expected 5+100=105)" z
      | Error e -> printfn "v1 error: %s" e.message)
    ();
  test
    ~init:(init ())
    ~handler:(make_handler ())
    ~private_menu:[ Request v2_caller ]
    ~client:(fun client ->
      let+ resp = call_caller_exn client v2_caller { a = 5; b = 7 } in
      match resp with
      | Ok { z } -> printfn "v2 client got z=%d (expected 5+7=12)" z
      | Error e -> printfn "v2 error: %s" e.message)
    ();
  test
    ~init:(init ())
    ~handler:(make_handler ())
    ~private_menu:[ Request v3_caller ]
    ~client:(fun client ->
      let+ resp = call_caller_exn client v3_caller { a = 10; b = 3 } in
      match resp with
      | Ok { y; z } -> printfn "v3 client got y=%d z=%d (expected 7, 13)" y z
      | Error e -> printfn "v3 error: %s" e.message)
    ();
  [%expect
    {|
    v1 client got z=105 (expected 5+100=105)
    server: finished.
    v2 client got z=12 (expected 5+7=12)
    server: finished.
    v3 client got y=7 z=13 (expected 7, 13)
    server: finished.
    |}]
;;

let%expect_test "caller converts: one v3 client against v1, v2, and v3 servers" =
  let open Sum_rpc in
  let run_against label server_setup =
    let handler = Handler.create ~on_init () in
    server_setup handler;
    test
      ~init:(init ())
      ~handler
      ~private_menu:[ Request caller ]
      ~client:(fun client ->
        let+ resp = call_caller_exn client caller { a = 10; b = 3 } in
        match resp with
        | Ok { y; z } -> printfn "%s -> y=%d z=%d" label y z
        | Error e -> printfn "%s -> error: %s" label e.message)
      ()
  in
  run_against "v1 server" (fun rpc ->
    Handler.implement_request
      rpc
      (Decl.Callee.Request.singleton v1)
      (fun _ { Stable.Query.V1.a } -> Fiber.return { Stable.Response.V1.z = a * 2 }));
  run_against "v2 server" (fun rpc ->
    Handler.implement_request
      rpc
      (Decl.Callee.Request.singleton v2)
      (fun _ { Stable.Query.V2.a; b } -> Fiber.return { Stable.Response.V1.z = a + b }));
  run_against "v3 server" (fun rpc ->
    Handler.implement_request
      rpc
      (Decl.Callee.Request.singleton v3)
      (fun _ { Stable.Query.V2.a; b } ->
         Fiber.return { Stable.Response.V2.y = a - b; z = a + b }));
  [%expect
    {|
    v1 server -> y=-1 z=20
    server: finished.
    v2 server -> y=-1 z=13
    server: finished.
    v3 server -> y=7 z=13
    server: finished.
    |}]
;;

let%expect_test "different client and server model types without lossy sentinels" =
  let open Sum_rpc in
  (* Server returns [V2.t = { y; z }]. Client models optional [y] so talking to
     a v2 server yields [y = None] instead of fabricating a sentinel value. *)
  let client_caller =
    Decl.Caller.Request.of_list_decreasing_preference
      [ Decl.Caller.Request.singleton v3
        |> Decl.Caller.Request.map_resp ~f:(fun { Stable.Response.V2.y; z } -> Some y, z)
      ; Decl.Caller.Request.singleton v2
        |> Decl.Caller.Request.map_resp ~f:(fun { Stable.Response.V1.z } -> None, z)
      ]
  in
  let run label server_callee =
    let handler = Handler.create ~on_init () in
    Handler.implement_request handler server_callee (fun _ { Stable.Query.V2.a; b } ->
      Fiber.return { Stable.Response.V2.y = a - b; z = a + b });
    test
      ~init:(init ())
      ~handler
      ~private_menu:[ Request client_caller ]
      ~client:(fun client ->
        let+ resp = call_caller_exn client client_caller { a = 10; b = 4 } in
        match resp with
        | Ok (Some y, z) -> printfn "%s -> Some y=%d, z=%d" label y z
        | Ok (None, z) -> printfn "%s -> None, z=%d" label z
        | Error e -> printfn "%s -> error: %s" label e.message)
      ()
  in
  let v2_only_callee =
    Decl.Callee.Request.singleton v2
    |> Decl.Callee.Request.map_resp ~f:Stable.Response.V2.to_v1
  in
  run "v2-only server" v2_only_callee;
  run "v3 server" callee;
  [%expect
    {|
    v2-only server -> None, z=14
    server: finished.
    v3 server -> Some y=6, z=14
    server: finished.
    |}]
;;

let%expect_test "method-name migration across distinct RPC names" =
  let old_rpc =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "legacy/count")
      ~version:1
      ~req:Conv.unit
      ~resp:Conv.int
  in
  let new_rpc =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "v2/stats")
      ~version:1
      ~req:Conv.unit
      ~resp:(Conv.pair Conv.int Conv.string)
  in
  let unified_callee =
    Decl.Callee.Request.singleton old_rpc
    |> Decl.Callee.Request.map_resp ~f:fst
    |> Decl.Callee.Request.add new_rpc
  in
  let unified_caller =
    Decl.Caller.Request.singleton old_rpc
    |> Decl.Caller.Request.map_resp ~f:(fun n -> n, "legacy")
    |> Decl.Caller.Request.add new_rpc
  in
  print_compat
    "new caller vs new server"
    (Decl.check_request_compatibility ~caller:unified_caller ~callee:unified_callee);
  print_compat
    "new caller vs old server"
    (Decl.check_request_compatibility
       ~caller:unified_caller
       ~callee:(Decl.Callee.Request.singleton old_rpc));
  print_compat
    "old caller vs new server"
    (Decl.check_request_compatibility
       ~caller:(Decl.Caller.Request.singleton old_rpc)
       ~callee:unified_callee);
  (* End-to-end: new client talks to new server -> uses v2/stats *)
  let new_server () =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc unified_callee (fun _ () -> Fiber.return (42, "fresh"));
    rpc
  in
  let old_server () =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc (Decl.Callee.Request.singleton old_rpc) (fun _ () ->
      Fiber.return 7);
    rpc
  in
  test
    ~init:(init ())
    ~handler:(new_server ())
    ~private_menu:[ Request unified_caller ]
    ~client:(fun client ->
      let+ resp = call_caller_exn client unified_caller () in
      match resp with
      | Ok (n, tag) -> printfn "new client + new server: (%d, %s)" n tag
      | Error e -> printfn "error: %s" e.message)
    ();
  test
    ~init:(init ())
    ~handler:(old_server ())
    ~private_menu:[ Request unified_caller ]
    ~client:(fun client ->
      let+ resp = call_caller_exn client unified_caller () in
      match resp with
      | Ok (n, tag) -> printfn "new client + old server: (%d, %s)" n tag
      | Error e -> printfn "error: %s" e.message)
    ();
  let old_caller = Decl.Caller.Request.singleton old_rpc in
  test
    ~init:(init ())
    ~handler:(new_server ())
    ~private_menu:[ Request old_caller ]
    ~client:(fun client ->
      let+ resp = call_caller_exn client old_caller () in
      match resp with
      | Ok n -> printfn "old client + new server: %d" n
      | Error e -> printfn "error: %s" e.message)
    ();
  [%expect
    {|
    new caller vs new server: Ok { method_ = "v2/stats"; version = 1 }
    new caller vs old server: Ok { method_ = "legacy/count"; version = 1 }
    old caller vs new server: Ok { method_ = "legacy/count"; version = 1 }
    new client + new server: (42, fresh)
    server: finished.
    new client + old server: (7, legacy)
    server: finished.
    old client + new server: 42
    server: finished.
    |}]
;;

let%expect_test "fallible conversions with map_req_result and map_resp_result" =
  let method_ = Method.Name.of_string "versioned/strict" in
  let v1 = Decl.Spec.Request.create ~method_ ~version:1 ~req:Conv.int ~resp:Conv.int in
  let callee =
    Decl.Callee.Request.singleton v1
    |> Decl.Callee.Request.map_req_result ~f:(fun x ->
      if x < 0
      then
        Error
          (Response.Error.create
             ~kind:Invalid_request
             ~message:"negative input rejected during upgrade"
             ())
      else Ok x)
    |> Decl.Callee.Request.map_resp_result ~f:(fun y ->
      if y > 100
      then
        Error
          (Response.Error.create
             ~kind:Invalid_request
             ~message:"response exceeds v1 range"
             ())
      else Ok y)
  in
  let caller = Decl.Caller.Request.singleton v1 in
  let strict_caller =
    Decl.Caller.Request.singleton v1
    |> Decl.Caller.Request.map_resp_result ~f:(fun y ->
      if y = 40
      then
        Error
          (Response.Error.create ~kind:Invalid_request ~message:"client rejected 40" ())
      else Ok y)
  in
  let menu =
    match Menu.of_list [ method_, 1 ] with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let staged =
    match Decl.Caller.Request.prepare strict_caller menu with
    | Ok s -> s
    | Error e -> raise (Version_error.E e)
  in
  (match staged.decode_resp (Conv.to_sexp Conv.int 40) with
   | Ok _ -> printfn "strict decode 40 -> unexpected Ok"
   | Error (Decl.Staged.Conversion e | Wire e) ->
     printfn "strict decode 40 -> Error (%s)" e.message);
  let handler = Handler.create ~on_init () in
  Handler.implement_request handler callee (fun _ x -> Fiber.return (x * 10));
  test
    ~init:(init ())
    ~handler
    ~private_menu:[ Request caller ]
    ~client:(fun client ->
      let check x =
        let+ res = call_caller_exn client caller x in
        match res with
        | Ok y -> printfn "call %d -> Ok %d" x y
        | Error e -> printfn "call %d -> Error (%s)" x e.message
      in
      let* () = check 5 in
      let* () = check (-1) in
      check 20)
    ();
  [%expect
    {|
    strict decode 40 -> Error (client rejected 40)
    call 5 -> Ok 50
    call -1 -> Error (negative input rejected during upgrade)
    call 20 -> Error (response exceeds v1 range)
    server: finished.
    |}]
;;

let%expect_test "versioned notifications, Both.Notification, and method-name migration" =
  let v1 =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string "versioned/note")
      ~version:1
      ~payload:Conv.string
  in
  let v2 =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string "versioned/note")
      ~version:2
      ~payload:(Conv.pair Conv.string Conv.int)
  in
  let both =
    Decl.Both.Notification.singleton v1
    |> Decl.Both.Notification.map_payload ~upgrade:(fun msg -> msg, 0) ~downgrade:fst
    |> Decl.Both.Notification.add v2
  in
  let callee = Decl.Both.Notification.callee both in
  let caller = Decl.Both.Notification.caller both in
  print_compat
    "notif compatibility"
    (Decl.check_notification_compatibility ~caller ~callee);
  let run_pair label ~client_caller ~server_callee msg =
    let received = Fiber.Ivar.create () in
    let handler = Handler.create ~on_init () in
    Handler.implement_notification handler server_callee (fun _ payload ->
      printfn "%s: server received %s" label payload;
      Fiber.Ivar.fill received ());
    test
      ~init:(init ())
      ~handler
      ~private_menu:[ Notification client_caller ]
      ~client:(fun client ->
        let* () = notify_caller_exn client client_caller msg in
        Fiber.Ivar.read received)
      ()
  in
  let fmt_pair (msg, prio) = Printf.sprintf "(%s, %d)" msg prio in
  let v1_caller = Decl.Caller.Notification.singleton v1 in
  let v1_callee = Decl.Callee.Notification.singleton v1 in
  (* v1 client -> v2 server *)
  run_pair
    "v1->v2"
    ~client_caller:v1_caller
    ~server_callee:(Decl.Callee.Notification.map_payload callee ~f:fmt_pair)
    "hello";
  (* v2 client -> v1 server (exercises Caller.Notification.map_payload) *)
  run_pair "v2->v1" ~client_caller:caller ~server_callee:v1_callee ("downgraded", 9);
  (* v2 client -> v2 server *)
  run_pair
    "v2->v2"
    ~client_caller:caller
    ~server_callee:(Decl.Callee.Notification.map_payload callee ~f:fmt_pair)
    ("native", 5);
  (* Actual method-name migration: legacy/note -> modern/note *)
  let legacy_spec =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string "legacy/note")
      ~version:1
      ~payload:Conv.string
  in
  let modern_spec =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string "modern/note")
      ~version:1
      ~payload:(Conv.pair Conv.string Conv.int)
  in
  let renamed_callee =
    Decl.Callee.Notification.of_list
      [ Decl.Callee.Notification.singleton legacy_spec
        |> Decl.Callee.Notification.map_payload ~f:(fun s -> Printf.sprintf "legacy:%s" s)
      ; Decl.Callee.Notification.singleton modern_spec
        |> Decl.Callee.Notification.map_payload ~f:(fun (s, n) ->
          Printf.sprintf "modern:%s:%d" s n)
      ]
  in
  let renamed_caller =
    Decl.Caller.Notification.singleton legacy_spec
    |> Decl.Caller.Notification.map_payload ~f:fst
    |> Decl.Caller.Notification.add modern_spec
  in
  print_compat
    "renamed notif compat"
    (Decl.check_notification_compatibility ~caller:renamed_caller ~callee:renamed_callee);
  run_pair
    "rename new->new"
    ~client_caller:renamed_caller
    ~server_callee:renamed_callee
    ("hi", 3);
  run_pair
    "rename new->old"
    ~client_caller:renamed_caller
    ~server_callee:(Decl.Callee.Notification.singleton legacy_spec)
    ("fallback", 4);
  run_pair
    "rename old->new"
    ~client_caller:(Decl.Caller.Notification.singleton legacy_spec)
    ~server_callee:renamed_callee
    "old";
  [%expect
    {|
    notif compatibility: Ok { method_ = "versioned/note"; version = 2 }
    v1->v2: server received (hello, 0)
    server: finished.
    v2->v1: server received downgraded
    server: finished.
    v2->v2: server received (native, 5)
    server: finished.
    renamed notif compat: Ok { method_ = "modern/note"; version = 1 }
    rename new->new: server received modern:hi:3
    server: finished.
    rename new->old: server received fallback
    server: finished.
    rename old->new: server received legacy:old
    server: finished.
    |}]
;;

let%expect_test "versioned long polling with Decl.Callee.Poll and Decl.Caller.Poll" =
  let poll_callee =
    Decl.Callee.Poll.singleton ~name:"counter" ~version:1 ~resp:Conv.int
    |> Decl.Callee.Poll.map_resp ~f:fst
    |> Decl.Callee.Poll.add
         ~name:"counter"
         ~version:2
         ~resp:(Conv.pair Conv.int Conv.string)
  in
  let poll_caller_v1 =
    Decl.Caller.Poll.singleton ~name:"counter" ~version:1 ~resp:Conv.int
  in
  let poll_caller_v2 =
    Decl.Caller.Poll.singleton ~name:"counter" ~version:1 ~resp:Conv.int
    |> Decl.Caller.Poll.map_resp ~f:(fun n -> n, "from-v1")
    |> Decl.Caller.Poll.add
         ~name:"counter"
         ~version:2
         ~resp:(Conv.pair Conv.int Conv.string)
  in
  (match Decl.check_poll_compatibility ~caller:poll_caller_v2 ~callee:poll_callee with
   | Ok (poll_d, cancel_d) ->
     printfn
       "poll compat: poll=%s cancel=%s"
       (Dyn.to_string (Decl.Description.to_dyn poll_d))
       (Dyn.to_string (Decl.Description.to_dyn cancel_d))
   | Error e ->
     printfn "poll compat error: %s" (Dyn.to_string (Decl.Compatibility_error.to_dyn e)));
  let make_server () =
    let step = ref 0 in
    let rpc = Handler.create ~on_init () in
    Handler.For_tests.implement_poll
      rpc
      poll_callee
      ~on_poll:(fun _ ->
        incr step;
        match !step with
        | 1 -> Fiber.return (Some (1, "first"))
        | 2 -> Fiber.return (Some (2, "second"))
        | _ -> Fiber.return None)
      ~on_cancel:(fun _ -> Fiber.return ());
    rpc
  in
  (* v1 client polls v2 server *)
  test
    ~init:(init ())
    ~handler:(make_server ())
    ~private_menu:[ Poll poll_caller_v1 ]
    ~client:(fun client ->
      let* stream = poll_caller_exn client poll_caller_v1 in
      let* a = Client.Stream.next stream in
      let* b = Client.Stream.next stream in
      let* c = Client.Stream.next stream in
      printfn
        "v1 poll client: %s %s %s"
        (Option.map a ~f:Int.to_string |> Option.value ~default:"None")
        (Option.map b ~f:Int.to_string |> Option.value ~default:"None")
        (Option.map c ~f:Int.to_string |> Option.value ~default:"None");
      Fiber.return ())
    ();
  (* v2 client polls v2 server *)
  test
    ~init:(init ())
    ~handler:(make_server ())
    ~private_menu:[ Poll poll_caller_v2 ]
    ~client:(fun client ->
      let* stream = poll_caller_exn client poll_caller_v2 in
      let* a = Client.Stream.next stream in
      let* () = Client.Stream.cancel stream in
      (match a with
       | Some (n, tag) -> printfn "v2 poll client: (%d, %s)" n tag
       | None -> printfn "v2 poll client: None");
      Fiber.return ())
    ();
  (* v2 client polls v1-only server (exercises Caller.Poll.map_resp) *)
  let make_v1_server () =
    let step = ref 0 in
    let rpc = Handler.create ~on_init () in
    Handler.For_tests.implement_poll
      rpc
      (Decl.Callee.Poll.singleton ~name:"counter" ~version:1 ~resp:Conv.int)
      ~on_poll:(fun _ ->
        incr step;
        match !step with
        | 1 -> Fiber.return (Some 7)
        | _ -> Fiber.return None)
      ~on_cancel:(fun _ -> Fiber.return ());
    rpc
  in
  test
    ~init:(init ())
    ~handler:(make_v1_server ())
    ~private_menu:[ Poll poll_caller_v2 ]
    ~client:(fun client ->
      let* stream = poll_caller_exn client poll_caller_v2 in
      let* a = Client.Stream.next stream in
      let* () = Client.Stream.cancel stream in
      (match a with
       | Some (n, tag) -> printfn "v2 client on v1 server: (%d, %s)" n tag
       | None -> printfn "v2 client on v1 server: None");
      Fiber.return ())
    ();
  [%expect
    {|
    poll compat: poll={ method_ = "poll/counter"; version = 2 } cancel={ method_ = "cancel-poll/counter"; version = 1 }
    v1 poll client: 1 2 None
    server: finished.
    v2 poll client: (1, first)
    server: finished.
    v2 client on v1 server: (7, from-v1)
    server: finished.
    |}]
;;

let%expect_test
    "backwards compatibility: mapped built-in callers and cross-version interop"
  =
  let v1_rpc =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "legacy/double")
      ~version:1
      ~req:Conv.int
      ~resp:Conv.int
  in
  let v2_rpc =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "legacy/double")
      ~version:2
      ~req:(Conv.pair Conv.int Conv.int)
      ~resp:Conv.int
  in
  let v1_callee = Decl.Callee.Request.singleton v1_rpc in
  let v2_caller =
    Decl.Caller.Request.singleton v1_rpc
    |> Decl.Caller.Request.map_req ~f:fst
    |> Decl.Caller.Request.add v2_rpc
  in
  let handler = Handler.create ~on_init () in
  Handler.implement_request handler v1_callee (fun _ x -> Fiber.return (x * 2));
  (* Also implement built-in [format] on the server *)
  Handler.implement_request
    handler
    (Decl.Both.Request.callee Procedures.Public.format)
    (fun _ _path -> Fiber.return Build_outcome_with_diagnostics.Success);
  (* Mapped caller over built-in [Procedures.Public.format], without adding to
     [private_menu] because [format] is already in [Builtin.declared_by_client]. *)
  let mapped_format_caller =
    Decl.Both.Request.caller Procedures.Public.format
    |> Decl.Caller.Request.map_resp ~f:(function
      | Build_outcome_with_diagnostics.Success -> "formatted-ok"
      | Failure _ -> "formatted-failed")
  in
  test
    ~init:(init ())
    ~handler
    ~private_menu:[ Request v2_caller ]
    ~client:(fun client ->
      let* r1 = call_caller_exn client v2_caller (21, 999) in
      (match r1 with
       | Ok n -> printfn "v2 caller -> v1 server: %d" n
       | Error e -> printfn "error: %s" e.message);
      let+ r2 = call_caller_exn client mapped_format_caller Path.dune_root in
      match r2 with
      | Ok s -> printfn "mapped builtin format: %s" s
      | Error e -> printfn "error: %s" e.message)
    ();
  (* v1 client talking to a v2 server *)
  let v2_callee =
    Decl.Callee.Request.singleton v1_rpc
    |> Decl.Callee.Request.map_req ~f:(fun x -> x, 1)
    |> Decl.Callee.Request.add v2_rpc
  in
  let v1_caller = Decl.Caller.Request.singleton v1_rpc in
  let handler2 = Handler.create ~on_init () in
  Handler.implement_request handler2 v2_callee (fun _ (x, mult) ->
    Fiber.return (x * (mult + 1)));
  test
    ~init:(init ())
    ~handler:handler2
    ~private_menu:[ Request v1_caller ]
    ~client:(fun client ->
      let+ resp = request_exn client v1_caller 15 in
      match resp with
      | Ok n -> printfn "v1 client -> v2 server: %d" n
      | Error e -> printfn "error: %s" e.message)
    ();
  [%expect
    {|
    v2 caller -> v1 server: 42
    mapped builtin format: formatted-ok
    server: finished.
    v1 client -> v2 server: 30
    server: finished.
    |}]
;;

let%expect_test "server-to-client versioned request" =
  let open Sum_rpc in
  let client_finish = Fiber.Ivar.create () in
  let pool = Fiber.Pool.create () in
  let on_upgrade session _menu =
    let* () =
      Fiber.Pool.task pool ~f:(fun () ->
        let* () = Fiber.Pool.close pool in
        let+ { Stable.Response.V2.y; z } =
          Session.request
            session
            caller
            (Id.make (Csexp.Atom "s2c"))
            { Stable.Query.V2.a = 9; b = 4 }
        in
        printfn "server got y=%d z=%d" y z)
    in
    Fiber.Ivar.fill client_finish ()
  in
  let handler = Handler.create ~on_init ~on_upgrade () in
  Handler.declare_request handler caller;
  let v1_callee = Decl.Callee.Request.singleton v1 in
  test
    ~init:(init ())
    ~handler
    ~private_menu:
      [ Handle_request
          ( v1_callee
          , fun { Stable.Query.V1.a } -> Fiber.return { Stable.Response.V1.z = a + 1 } )
      ]
    ~client:(fun _ ->
      Fiber.fork_and_join_unit
        (fun () -> Fiber.Ivar.read client_finish)
        (fun () -> Fiber.Pool.run pool))
    ();
  [%expect
    {|
    server got y=-1 z=10
    server: finished.
    |}]
;;

let%expect_test "all built-in procedures are self-compatible" =
  List.iter Procedures.Builtin.all ~f:(function
    | Procedures.Builtin.Request proc ->
      let caller = Decl.Both.Request.caller proc in
      let callee = Decl.Both.Request.callee proc in
      (match Decl.check_request_compatibility ~caller ~callee with
       | Ok { Decl.Description.method_; version } ->
         printfn "request %s -> v%d" (Method.Name.to_string method_) version
       | Error e -> printfn "FAIL %s" (Dyn.to_string (Decl.Compatibility_error.to_dyn e)))
    | Procedures.Builtin.Notification proc ->
      let caller = Decl.Both.Notification.caller proc in
      let callee = Decl.Both.Notification.callee proc in
      (match Decl.check_notification_compatibility ~caller ~callee with
       | Ok { Decl.Description.method_; version } ->
         printfn "notification %s -> v%d" (Method.Name.to_string method_) version
       | Error e -> printfn "FAIL %s" (Dyn.to_string (Decl.Compatibility_error.to_dyn e))));
  [%expect
    {|
    request ping -> v1
    request diagnostics -> v2
    notification shutdown -> v1
    request format -> v3
    request flush-file-watcher -> v1
    request format-dune-file -> v1
    request promote -> v1
    request promote_many -> v3
    request pending_promotions -> v1
    request build_dir -> v1
    request runtest -> v1
    request server_info -> v1
    request get-concurrency -> v1
    request set-concurrency -> v1
    request build -> v2
    notification cancel-request -> v1
    request job_output -> v1
    request dap/initialize -> v1
    request dap/build-deps -> v1
    notification notify/abort -> v1
    notification notify/log -> v1
    request poll/running-jobs -> v1
    request poll/diagnostic -> v2
    request poll/progress -> v3
    notification cancel-poll/running-jobs -> v1
    notification cancel-poll/diagnostic -> v1
    notification cancel-poll/progress -> v1
    |}]
;;

let%expect_test "Versioned.Builder shape conflict detection and shared fallback" =
  let module V = Dune_rpc.Versioned.Make (Rpc.Private.Fiber) in
  let old_rpc =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "shared/old")
      ~version:1
      ~req:Conv.int
      ~resp:Conv.int
  in
  let bad_old_rpc =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "shared/old")
      ~version:1
      ~req:Conv.string
      ~resp:Conv.int
  in
  let new_a =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "split/a")
      ~version:1
      ~req:Conv.int
      ~resp:Conv.int
  in
  let new_b =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "split/b")
      ~version:1
      ~req:Conv.int
      ~resp:Conv.int
  in
  let caller_a = Decl.Caller.Request.singleton old_rpc |> Decl.Caller.Request.add new_a in
  let caller_b = Decl.Caller.Request.singleton old_rpc |> Decl.Caller.Request.add new_b in
  let b = V.Builder.create () in
  V.Builder.declare_request b caller_a;
  V.Builder.declare_request b caller_b;
  printfn
    "shared fallback declared count: %d"
    (List.length (V.Builder.registered_procedures b));
  (match V.Builder.declare_request b (Decl.Caller.Request.singleton bad_old_rpc) with
   | () -> printfn "unexpectedly succeeded"
   | exception Code_error.E e -> printfn "shape conflict caught: %s" e.message);
  [%expect
    {|
    shared fallback declared count: 3
    shape conflict caught: conflicting wire shapes for declared RPC method
    |}]
;;

let%expect_test "Version_error.payload for multi-version single-method vs multi-method" =
  let empty_menu =
    match Menu.of_list [] with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let show_payload label caller =
    match Decl.Caller.Request.prepare caller empty_menu with
    | Ok _ -> printfn "%s: unexpected ok" label
    | Error err ->
      let payload =
        match Version_error.payload err with
        | None -> "<none>"
        | Some sexp -> Sexp.to_string sexp
      in
      printfn "%s: %s" label payload
  in
  show_payload
    "build (single method, 2 versions)"
    (Decl.Both.Request.caller Procedures.Public.build);
  let multi_method =
    let v1 =
      Decl.Spec.Request.create
        ~method_:(Method.Name.of_string "legacy/op")
        ~version:1
        ~req:Conv.unit
        ~resp:Conv.unit
    in
    let v2 =
      Decl.Spec.Request.create
        ~method_:(Method.Name.of_string "modern/op")
        ~version:1
        ~req:Conv.unit
        ~resp:Conv.unit
    in
    Decl.Caller.Request.singleton v1 |> Decl.Caller.Request.add v2
  in
  show_payload "renamed (two methods)" multi_method;
  [%expect
    {|
    build (single method, 2 versions): ((method build))
    renamed (two methods): ((methods ((modern/op 1) (legacy/op 1))))
    |}]
;;

let%expect_test "Caller.Request.map_resp_result error preserves client session" =
  let method_ = Method.Name.of_string "versioned/strict-resp" in
  let spec = Decl.Spec.Request.create ~method_ ~version:1 ~req:Conv.int ~resp:Conv.int in
  let ok_caller = Decl.Caller.Request.singleton spec in
  let strict_caller =
    ok_caller
    |> Decl.Caller.Request.map_resp_result ~f:(fun n ->
      if n > 0
      then Ok n
      else
        Error
          (Response.Error.create
             ~kind:Invalid_request
             ~message:(Printf.sprintf "client rejected %d" n)
             ()))
  in
  let handler =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc (Decl.Callee.Request.singleton spec) (fun _ x ->
      Fiber.return x);
    rpc
  in
  test
    ~init:(init ())
    ~private_menu:[ Client.Request ok_caller ]
    ~client:(fun client ->
      let* res1 =
        Fiber.collect_errors (fun () -> call_caller_exn client strict_caller (-5))
      in
      (match res1 with
       | Ok (Ok n) -> printfn "first call ok: %d" n
       | Ok (Error err) -> printfn "first call error: %s" (Response.Error.message err)
       | Error exns ->
         printfn
           "first call raised: %s"
           (List.map exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
              match exn with
              | Code_error.E e -> "Code_error: " ^ e.message
              | e -> Printexc.to_string e)
            |> String.concat ~sep:", "));
      let+ res2 =
        Fiber.collect_errors (fun () -> call_caller_exn client strict_caller 7)
      in
      match res2 with
      | Ok (Ok n) -> printfn "second call ok: %d" n
      | Ok (Error err) -> printfn "second call error: %s" (Response.Error.message err)
      | Error exns ->
        printfn
          "second call raised: %s"
          (List.map exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
             match exn with
             | Code_error.E e -> "Code_error: " ^ e.message
             | e -> Printexc.to_string e)
           |> String.concat ~sep:", "))
    ~handler
    ();
  [%expect
    {|
    first call error: client rejected -5
    second call ok: 7
    server: finished.
    |}]
;;

let%expect_test "Poll negotiation pairs poll/<name> with matching cancel-poll/<name>" =
  let caller =
    Decl.Caller.Poll.singleton ~name:"old" ~version:1 ~resp:Conv.int
    |> Decl.Caller.Poll.add ~name:"new" ~version:1 ~resp:Conv.int
  in
  let callee =
    Decl.Callee.Poll.singleton ~name:"old" ~version:1 ~resp:Conv.int
    |> Decl.Callee.Poll.add ~name:"new" ~version:2 ~resp:Conv.int
  in
  (match Decl.check_poll_compatibility ~caller ~callee with
   | Ok (poll_d, cancel_d) ->
     printfn
       "check_poll_compatibility: (%s v%d, %s v%d)"
       (Method.Name.to_string poll_d.method_)
       poll_d.version
       (Method.Name.to_string cancel_d.method_)
       cancel_d.version
   | Error e ->
     printfn
       "check_poll_compatibility error: %s"
       (Dyn.to_string (Decl.Compatibility_error.to_dyn e)));
  let handler =
    let rpc = Handler.create ~on_init () in
    Handler.For_tests.implement_poll
      rpc
      (Decl.Callee.Poll.singleton ~name:"old" ~version:1 ~resp:Conv.int)
      ~on_poll:(fun _ -> Fiber.return (Some 10))
      ~on_cancel:(fun _ ->
        printfn "server: cancelled old";
        Fiber.return ());
    Handler.For_tests.implement_poll
      rpc
      (Decl.Callee.Poll.singleton ~name:"new" ~version:2 ~resp:Conv.int)
      ~on_poll:(fun _ -> Fiber.return (Some 20))
      ~on_cancel:(fun _ ->
        printfn "server: cancelled new";
        Fiber.return ());
    rpc
  in
  test
    ~init:(init ())
    ~private_menu:[ Client.Poll caller ]
    ~client:(fun client ->
      let* stream = poll_caller_exn client caller in
      let* item = Client.Stream.next stream in
      printfn
        "client polled: %s"
        (Option.map item ~f:Int.to_string |> Option.value ~default:"none");
      Client.Stream.cancel stream)
    ~handler
    ();
  [%expect
    {|
    check_poll_compatibility: (poll/old v1, cancel-poll/old v1)
    client polled: 10
    server: cancelled old
    server: finished.
    |}]
;;

let%expect_test
    "prepare_request ignores implemented fallback method in multi-method caller"
  =
  let module V = Dune_rpc.Versioned.Make (Rpc.Private.Fiber) in
  let new_m = Method.Name.of_string "multi/new" in
  let old_m = Method.Name.of_string "multi/old" in
  let new_spec =
    Decl.Spec.Request.create ~method_:new_m ~version:1 ~req:Conv.int ~resp:Conv.int
  in
  let old_spec =
    Decl.Spec.Request.create ~method_:old_m ~version:1 ~req:Conv.int ~resp:Conv.int
  in
  let b = V.Builder.create () in
  V.Builder.declare_request b (Decl.Caller.Request.singleton new_spec);
  V.Builder.implement_request b (Decl.Callee.Request.singleton old_spec) (fun () x ->
    Fiber.return x);
  let menu =
    match Menu.of_list [ new_m, 1; old_m, 1 ] with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let handler = V.Builder.to_handler b ~menu in
  let caller =
    Decl.Caller.Request.singleton old_spec |> Decl.Caller.Request.add new_spec
  in
  (match V.Handler.prepare_request handler caller with
   | Ok staged ->
     let { Call.method_; _ } = staged.encode_req 1 in
     printfn "prepared: %s" (Method.Name.to_string method_)
   | Error e -> printfn "version error: %s" (Version_error.message e)
   | exception Code_error.E e -> printfn "raised Code_error: %s" e.message);
  [%expect {| prepared: multi/new |}]
;;

let%expect_test
    "check_request_compatibility checks all shared versions, caller conflicts, and \
     canonical shapes"
  =
  let method_ = Method.Name.of_string "compat/check" in
  let v1_ok = Decl.Spec.Request.create ~method_ ~version:1 ~req:Conv.int ~resp:Conv.int in
  let v1_bad =
    Decl.Spec.Request.create ~method_ ~version:1 ~req:Conv.string ~resp:Conv.int
  in
  let v2 = Decl.Spec.Request.create ~method_ ~version:2 ~req:Conv.int ~resp:Conv.int in
  let show label res =
    match res with
    | Ok { Decl.Description.method_; version } ->
      printfn "%s: Ok (%s v%d)" label (Method.Name.to_string method_) version
    | Error err ->
      let tag =
        match err with
        | Decl.Compatibility_error.Duplicate_callee_rpcs _ -> "Duplicate_callee_rpcs"
        | Conflicting_caller_shapes { description; _ } ->
          Printf.sprintf
            "Conflicting_caller_shapes (%s v%d)"
            (Method.Name.to_string description.method_)
            description.version
        | No_common_rpc _ -> "No_common_rpc"
        | Shape_mismatch { description; _ } ->
          Printf.sprintf
            "Shape_mismatch (%s v%d)"
            (Method.Name.to_string description.method_)
            description.version
      in
      printfn "%s: Error %s" label tag
  in
  let callee_v1_v2 = Decl.Callee.Request.singleton v1_ok |> Decl.Callee.Request.add v2 in
  let caller_broken_v1 =
    Decl.Caller.Request.singleton v1_bad
    |> Decl.Caller.Request.map_req ~f:Int.to_string
    |> Decl.Caller.Request.add v2
  in
  show
    "broken older v1 hidden behind ok v2"
    (Decl.check_request_compatibility ~caller:caller_broken_v1 ~callee:callee_v1_v2);
  let caller_conflicting_v1 =
    Decl.Caller.Request.singleton v1_bad
    |> Decl.Caller.Request.map_req ~f:Int.to_string
    |> Decl.Caller.Request.add v1_ok
  in
  show
    "conflicting caller shapes for v1"
    (Decl.check_request_compatibility
       ~caller:caller_conflicting_v1
       ~callee:(Decl.Callee.Request.singleton v1_ok));
  let iso_spec =
    Decl.Spec.Request.create
      ~method_
      ~version:1
      ~req:(Conv.iso Conv.int Fun.id Fun.id)
      ~resp:Conv.int
  in
  show
    "Conv.iso wire-equivalent shape"
    (Decl.check_request_compatibility
       ~caller:(Decl.Caller.Request.singleton iso_spec)
       ~callee:(Decl.Callee.Request.singleton v1_ok));
  [%expect
    {|
    broken older v1 hidden behind ok v2: Error Shape_mismatch (compat/check v1)
    conflicting caller shapes for v1: Error Conflicting_caller_shapes (compat/check v1)
    Conv.iso wire-equivalent shape: Ok (compat/check v1)
    |}]
;;

let%expect_test "poll rename, error matrix, missing cancel, and implement_long_poll" =
  let legacy_caller =
    Decl.Caller.Poll.singleton ~name:"legacy-cnt" ~version:1 ~resp:Conv.int
  in
  let migrated_caller =
    legacy_caller
    |> Decl.Caller.Poll.map_resp ~f:(fun n -> n, "legacy")
    |> Decl.Caller.Poll.add
         ~name:"v2-cnt"
         ~version:1
         ~resp:(Conv.pair Conv.int Conv.string)
  in
  let legacy_callee =
    Decl.Callee.Poll.singleton ~name:"legacy-cnt" ~version:1 ~resp:Conv.int
  in
  let migrated_callee =
    legacy_callee
    |> Decl.Callee.Poll.map_resp ~f:fst
    |> Decl.Callee.Poll.add
         ~name:"v2-cnt"
         ~version:1
         ~resp:(Conv.pair Conv.int Conv.string)
  in
  let show_poll_compat label res =
    match res with
    | Ok (p, c) ->
      printfn
        "%s: Ok (%s v%d, %s v%d)"
        label
        (Method.Name.to_string p.Decl.Description.method_)
        p.version
        (Method.Name.to_string c.Decl.Description.method_)
        c.version
    | Error err ->
      let tag =
        match err with
        | Decl.Compatibility_error.Duplicate_callee_rpcs _ -> "Duplicate_callee_rpcs"
        | Conflicting_caller_shapes _ -> "Conflicting_caller_shapes"
        | No_common_rpc _ -> "No_common_rpc"
        | Shape_mismatch _ -> "Shape_mismatch"
      in
      printfn "%s: Error %s" label tag
  in
  show_poll_compat
    "migrated vs migrated"
    (Decl.check_poll_compatibility ~caller:migrated_caller ~callee:migrated_callee);
  show_poll_compat
    "migrated vs legacy"
    (Decl.check_poll_compatibility ~caller:migrated_caller ~callee:legacy_callee);
  show_poll_compat
    "legacy vs migrated"
    (Decl.check_poll_compatibility ~caller:legacy_caller ~callee:migrated_callee);
  show_poll_compat
    "no common poll"
    (Decl.check_poll_compatibility
       ~caller:(Decl.Caller.Poll.singleton ~name:"a" ~version:1 ~resp:Conv.int)
       ~callee:(Decl.Callee.Poll.singleton ~name:"b" ~version:1 ~resp:Conv.int));
  let bad_cancel_callee =
    Decl.Callee.Poll.make
      ~poll:(Decl.Callee.Poll.poll legacy_callee)
      ~cancel:
        (Decl.Spec.Notification.create
           ~method_:(Method.Name.of_string "cancel-poll/other")
           ~version:1
           ~payload:Id.sexp
         |> Decl.Callee.Notification.singleton)
  in
  show_poll_compat
    "no common cancel"
    (Decl.check_poll_compatibility ~caller:legacy_caller ~callee:bad_cancel_callee);
  show_poll_compat
    "poll shape mismatch"
    (Decl.check_poll_compatibility
       ~caller:(Decl.Caller.Poll.singleton ~name:"x" ~version:1 ~resp:Conv.string)
       ~callee:(Decl.Callee.Poll.singleton ~name:"x" ~version:1 ~resp:Conv.int));
  let dup_poll_callee =
    Decl.Callee.Poll.make
      ~poll:
        (Decl.Callee.Request.of_list
           [ Decl.Callee.Poll.poll legacy_callee; Decl.Callee.Poll.poll legacy_callee ])
      ~cancel:(Decl.Callee.Poll.cancel legacy_callee)
  in
  show_poll_compat
    "duplicate callee poll"
    (Decl.check_poll_compatibility ~caller:legacy_caller ~callee:dup_poll_callee);
  (* Client.poll returns Error when server implements poll without cancel *)
  let missing_cancel_handler =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc (Decl.Callee.Poll.poll legacy_callee) (fun _ _ ->
      Fiber.return (Some 1));
    rpc
  in
  test
    ~init:(init ())
    ~handler:missing_cancel_handler
    ~private_menu:[ Poll legacy_caller ]
    ~client:(fun client ->
      let+ res = Client.poll client legacy_caller in
      match res with
      | Ok _ -> printfn "missing cancel: unexpected Ok"
      | Error e -> printfn "missing cancel: Error (%s)" (Version_error.message e))
    ();
  (* Multi-version Handler.implement_long_poll with Svar *)
  let svar = Fiber.Svar.create (1, "init") in
  let make_svar_handler () =
    let rpc = Handler.create ~on_init () in
    Handler.implement_long_poll
      rpc
      migrated_callee
      (Rpc.Long_poll.Source.Svar svar)
      ~equal:(Tuple.T2.equal Int.equal String.equal)
      ~diff:(fun ~last:_ ~now -> now);
    rpc
  in
  test
    ~init:(init ())
    ~handler:(make_svar_handler ())
    ~private_menu:[ Poll legacy_caller ]
    ~client:(fun client ->
      let* stream = poll_caller_exn client legacy_caller in
      let* v = Client.Stream.next stream in
      let+ () = Client.Stream.cancel stream in
      printfn
        "long_poll legacy client: %s"
        (Option.map v ~f:Int.to_string |> Option.value ~default:"None"))
    ();
  test
    ~init:(init ())
    ~handler:(make_svar_handler ())
    ~private_menu:[ Poll migrated_caller ]
    ~client:(fun client ->
      let* stream = poll_caller_exn client migrated_caller in
      let* v = Client.Stream.next stream in
      let+ () = Client.Stream.cancel stream in
      match v with
      | Some (n, tag) -> printfn "long_poll migrated client: (%d, %s)" n tag
      | None -> printfn "long_poll migrated client: None")
    ();
  [%expect
    {|
    migrated vs migrated: Ok (poll/v2-cnt v1, cancel-poll/v2-cnt v1)
    migrated vs legacy: Ok (poll/legacy-cnt v1, cancel-poll/legacy-cnt v1)
    legacy vs migrated: Ok (poll/legacy-cnt v1, cancel-poll/legacy-cnt v1)
    no common poll: Error No_common_rpc
    no common cancel: Error No_common_rpc
    poll shape mismatch: Error Shape_mismatch
    duplicate callee poll: Error Duplicate_callee_rpcs
    missing cancel: Error (remote and local have no common version for method)
    server: finished.
    long_poll legacy client: 1
    server: finished.
    long_poll migrated client: (1, init)
    server: finished.
    |}]
;;

let%expect_test "Handler and Builder error paths, invalid method, duplicates, and with_id"
  =
  let module V = Dune_rpc.Versioned.Make (Rpc.Private.Fiber) in
  let make_menu entries =
    match Menu.of_list entries with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  let req_m = Method.Name.of_string "err/req" in
  let notif_m = Method.Name.of_string "err/notif" in
  let req_v1 =
    Decl.Spec.Request.create ~method_:req_m ~version:1 ~req:Conv.int ~resp:Conv.int
  in
  let req_v1_bad =
    Decl.Spec.Request.create ~method_:req_m ~version:1 ~req:Conv.string ~resp:Conv.int
  in
  let notif_v1 =
    Decl.Spec.Notification.create ~method_:notif_m ~version:1 ~payload:Conv.int
  in
  let notif_v1_bad =
    Decl.Spec.Notification.create ~method_:notif_m ~version:1 ~payload:Conv.string
  in
  (* "invalid method" for undeclared prepare_request and prepare_notification *)
  let empty_h = V.Builder.to_handler (V.Builder.create ()) ~menu:(make_menu []) in
  (match V.Handler.prepare_request empty_h (Decl.Caller.Request.singleton req_v1) with
   | Ok _ -> printfn "undeclared req: unexpected ok"
   | Error e -> printfn "undeclared req: %s" (Version_error.message e));
  (match
     V.Handler.prepare_notification empty_h (Decl.Caller.Notification.singleton notif_v1)
   with
   | Ok _ -> printfn "undeclared notif: unexpected ok"
   | Error e -> printfn "undeclared notif: %s" (Version_error.message e));
  (* Shape conflict on prepare_request and undeclared version on prepare_notification *)
  let b = V.Builder.create () in
  V.Builder.declare_request b (Decl.Caller.Request.singleton req_v1);
  V.Builder.declare_notification b (Decl.Caller.Notification.singleton notif_v1);
  let h_conflict = V.Builder.to_handler b ~menu:(make_menu [ req_m, 1; notif_m, 99 ]) in
  printfn
    "handler menu has req_m: %b"
    (Option.is_some (Menu.find (V.Handler.menu h_conflict) req_m));
  (match
     V.Handler.prepare_request h_conflict (Decl.Caller.Request.singleton req_v1_bad)
   with
   | Ok _ | Error _ -> printfn "shape conflict req: unexpected non-raise"
   | exception Code_error.E e -> printfn "shape conflict req: %s" e.message);
  (match
     V.Handler.prepare_notification
       h_conflict
       (Decl.Caller.Notification.singleton notif_v1)
   with
   | Ok _ | Error _ -> printfn "bad menu notif: unexpected non-raise"
   | exception Code_error.E e -> printfn "bad menu notif: %s" e.message);
  let h_notif_shape = V.Builder.to_handler b ~menu:(make_menu [ notif_m, 1 ]) in
  (match
     V.Handler.prepare_notification
       h_notif_shape
       (Decl.Caller.Notification.singleton notif_v1_bad)
   with
   | Ok _ | Error _ -> printfn "shape conflict notif: unexpected non-raise"
   | exception Code_error.E e -> printfn "shape conflict notif: %s" e.message);
  (* Callee decode/encode errors and handle_request / handle_notification errors *)
  let run_fiber f = Scheduler.run (Scheduler.create ()) f in
  let b_impl = V.Builder.create () in
  let raising_req =
    Decl.Callee.Request.singleton req_v1
    |> Decl.Callee.Request.map_req ~f:(fun n -> if n = 0 then failwith "req boom" else n)
    |> Decl.Callee.Request.map_resp ~f:(fun n ->
      if n = 99 then failwith "resp boom" else n)
  in
  V.Builder.implement_request_with_id b_impl raising_req (fun () id n ->
    if n = 1
    then (
      printfn "with_id got id=%s" (Sexp.to_string (Id.to_sexp id));
      Fiber.return 42)
    else Fiber.return 99);
  let { Versioned.requests; notifications } =
    V.Builder.registered_procedures_by_kind b_impl
  in
  printfn
    "registered_procedures_by_kind: reqs=%d notifs=%d"
    (List.length requests)
    (List.length notifications);
  let h_impl = V.Builder.to_handler b_impl ~menu:(make_menu [ req_m, 1 ]) in
  let call params =
    run_fiber
      (V.Handler.handle_request
         h_impl
         ()
         (Id.make (Atom "id-7"), { Call.method_ = req_m; params }))
  in
  (match call (Atom "1") with
   | Ok s -> printfn "with_id ok: %s" (Sexp.to_string s)
   | Error e -> printfn "with_id err: %s" e.message);
  (match call (Atom "0") with
   | Ok _ -> printfn "req boom: unexpected ok"
   | Error e -> printfn "req boom: %s" e.message);
  (match call (Atom "2") with
   | Ok _ -> printfn "resp boom: unexpected ok"
   | Error e -> printfn "resp boom: %s" e.message);
  (match call (Atom "not-an-int") with
   | Ok _ -> printfn "malformed req: unexpected ok"
   | Error e -> printfn "malformed req: %s" e.message);
  let h_unimpl = V.Builder.to_handler b_impl ~menu:(make_menu [ req_m, 2 ]) in
  (match
     run_fiber
       (V.Handler.handle_request
          h_unimpl
          ()
          (Id.make (Atom "1"), { Call.method_ = req_m; params = Atom "1" }))
   with
   | Ok _ | Error _ -> printfn "unimplemented version: unexpected non-raise"
   | exception Code_error.E e -> printfn "unimplemented version: %s" e.message);
  (* Builder internal duplicate callee checks & notification shared fallback *)
  let check_exn label f =
    match f () with
    | () -> printfn "%s: ok" label
    | exception Code_error.E e -> printfn "%s: %s" label e.message
  in
  check_exn "internal dup req callee" (fun () ->
    let b = V.Builder.create () in
    let dup = Decl.Callee.Request.singleton req_v1 |> Decl.Callee.Request.add req_v1 in
    V.Builder.implement_request b dup (fun () x -> Fiber.return x));
  check_exn "internal dup notif callee" (fun () ->
    let b = V.Builder.create () in
    let dup =
      Decl.Callee.Notification.singleton notif_v1 |> Decl.Callee.Notification.add notif_v1
    in
    V.Builder.implement_notification b dup (fun () _ -> Fiber.return ()));
  check_exn "duplicate implement_notification across calls" (fun () ->
    let b = V.Builder.create () in
    let c = Decl.Callee.Notification.singleton notif_v1 in
    V.Builder.implement_notification b c (fun () _ -> Fiber.return ());
    V.Builder.implement_notification b c (fun () _ -> Fiber.return ()));
  check_exn "shared fallback declare_notification" (fun () ->
    let b = V.Builder.create () in
    let c = Decl.Caller.Notification.singleton notif_v1 in
    V.Builder.declare_notification b c;
    V.Builder.declare_notification b c);
  check_exn "implement then declare request" (fun () ->
    let b = V.Builder.create () in
    V.Builder.implement_request b (Decl.Callee.Request.singleton req_v1) (fun () x ->
      Fiber.return x);
    V.Builder.declare_request b (Decl.Caller.Request.singleton req_v1));
  check_exn "implement then declare notification" (fun () ->
    let b = V.Builder.create () in
    V.Builder.implement_notification
      b
      (Decl.Callee.Notification.singleton notif_v1)
      (fun () _ -> Fiber.return ());
    V.Builder.declare_notification b (Decl.Caller.Notification.singleton notif_v1));
  [%expect
    {|
    undeclared req: invalid method
    undeclared notif: invalid method
    handler menu has req_m: true
    shape conflict req: conflicting wire shapes for declared RPC method
    bad menu notif: bug with version negotiation; selected bad method version
    shape conflict notif: conflicting wire shapes for declared RPC method
    registered_procedures_by_kind: reqs=1 notifs=0
    with_id got id=id-7
    with_id ok: 42
    req boom: Unable to decode request
    resp boom: Unable to encode response
    malformed req: unable to read int
    unimplemented version: bug with version negotiation; selected bad method version
    internal dup req callee: Duplicate RPCs in Decl.Callee
    internal dup notif callee: Duplicate RPCs in Decl.Callee
    duplicate implement_notification across calls: attempted to register duplicate generations for RPC method
    shared fallback declare_notification: ok
    implement then declare request: attempted to implement and declare method
    implement then declare notification: attempted to implement and declare method
    |}]
;;

let%expect_test "notification compatibility failures and multi-method preference order" =
  let m_a = Method.Name.of_string "pref/a" in
  let m_b = Method.Name.of_string "pref/b" in
  let na = Decl.Spec.Notification.create ~method_:m_a ~version:1 ~payload:Conv.int in
  let nb = Decl.Spec.Notification.create ~method_:m_b ~version:1 ~payload:Conv.int in
  let na_str =
    Decl.Spec.Notification.create ~method_:m_a ~version:1 ~payload:Conv.string
  in
  let show_compat label res =
    match res with
    | Ok { Decl.Description.method_; version } ->
      printfn "%s: Ok (%s v%d)" label (Method.Name.to_string method_) version
    | Error err ->
      let tag =
        match err with
        | Decl.Compatibility_error.Duplicate_callee_rpcs _ -> "Duplicate_callee_rpcs"
        | Conflicting_caller_shapes _ -> "Conflicting_caller_shapes"
        | No_common_rpc _ -> "No_common_rpc"
        | Shape_mismatch _ -> "Shape_mismatch"
      in
      printfn "%s: Error %s" label tag
  in
  show_compat
    "notif no common"
    (Decl.check_notification_compatibility
       ~caller:(Decl.Caller.Notification.singleton na)
       ~callee:(Decl.Callee.Notification.singleton nb));
  show_compat
    "notif shape mismatch"
    (Decl.check_notification_compatibility
       ~caller:(Decl.Caller.Notification.singleton na_str)
       ~callee:(Decl.Callee.Notification.singleton na));
  show_compat
    "notif dup callee"
    (Decl.check_notification_compatibility
       ~caller:(Decl.Caller.Notification.singleton na)
       ~callee:(Decl.Callee.Notification.singleton na |> Decl.Callee.Notification.add na));
  show_compat
    "notif conflicting caller"
    (Decl.check_notification_compatibility
       ~caller:
         (Decl.Caller.Notification.singleton na_str
          |> Decl.Caller.Notification.map_payload ~f:Int.to_string
          |> Decl.Caller.Notification.add na)
       ~callee:(Decl.Callee.Notification.singleton na));
  (* Request resp-only shape mismatch and preference order across distinct methods *)
  let ra =
    Decl.Spec.Request.create ~method_:m_a ~version:1 ~req:Conv.int ~resp:Conv.int
  in
  let ra_bad_resp =
    Decl.Spec.Request.create ~method_:m_a ~version:1 ~req:Conv.int ~resp:Conv.string
  in
  let rb =
    Decl.Spec.Request.create ~method_:m_b ~version:1 ~req:Conv.int ~resp:Conv.int
  in
  let callee_ab = Decl.Callee.Request.singleton ra |> Decl.Callee.Request.add rb in
  show_compat
    "req resp-only mismatch"
    (Decl.check_request_compatibility
       ~caller:(Decl.Caller.Request.singleton ra_bad_resp)
       ~callee:(Decl.Callee.Request.singleton ra));
  let prefer_b =
    Decl.Caller.Request.of_list_decreasing_preference
      [ Decl.Caller.Request.singleton rb; Decl.Caller.Request.singleton ra ]
  in
  let prefer_a =
    Decl.Caller.Request.of_list_decreasing_preference
      [ Decl.Caller.Request.singleton ra; Decl.Caller.Request.singleton rb ]
  in
  show_compat
    "prefer [b; a]"
    (Decl.check_request_compatibility ~caller:prefer_b ~callee:callee_ab);
  show_compat
    "prefer [a; b]"
    (Decl.check_request_compatibility ~caller:prefer_a ~callee:callee_ab);
  [%expect
    {|
    notif no common: Error No_common_rpc
    notif shape mismatch: Error Shape_mismatch
    notif dup callee: Error Duplicate_callee_rpcs
    notif conflicting caller: Error Conflicting_caller_shapes
    req resp-only mismatch: Error Shape_mismatch
    prefer [b; a]: Ok (pref/b v1)
    prefer [a; b]: Ok (pref/a v1)
    |}]
;;

let%expect_test "server-to-client notifications, reverse request, and Client.Batch" =
  let req_m = Method.Name.of_string "s2c/req" in
  let req_v1 =
    Decl.Spec.Request.create ~method_:req_m ~version:1 ~req:Conv.int ~resp:Conv.int
  in
  let req_v2 =
    Decl.Spec.Request.create
      ~method_:req_m
      ~version:2
      ~req:(Conv.pair Conv.int Conv.int)
      ~resp:Conv.int
  in
  let notif_m = Method.Name.of_string "s2c/notif" in
  let notif_v1 =
    Decl.Spec.Notification.create ~method_:notif_m ~version:1 ~payload:Conv.string
  in
  let notif_v2 =
    Decl.Spec.Notification.create
      ~method_:notif_m
      ~version:2
      ~payload:(Conv.pair Conv.string Conv.int)
  in
  let notif_both =
    Decl.Both.Notification.singleton notif_v1
    |> Decl.Both.Notification.map_payload ~upgrade:(fun s -> s, 0) ~downgrade:fst
    |> Decl.Both.Notification.add notif_v2
  in
  (* v1 server -> v2 client request & v2 server -> v1 client notification *)
  let req_callee_v2 =
    Decl.Callee.Request.singleton req_v1
    |> Decl.Callee.Request.map_req ~f:(fun x -> x, 10)
    |> Decl.Callee.Request.add req_v2
  in
  let strict_req_v1 =
    Decl.Caller.Request.singleton req_v1
    |> Decl.Caller.Request.map_resp_result ~f:(fun n ->
      if n < 0
      then
        Error
          (Response.Error.create ~kind:Invalid_request ~message:"server rejected resp" ())
      else Ok n)
  in
  let trigger =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string "s2c/trigger")
      ~version:1
      ~req:Conv.unit
      ~resp:Conv.unit
    |> Decl.Both.Request.singleton
  in
  let client_done = Fiber.Ivar.create () in
  let handler =
    let rpc = Handler.create ~on_init () in
    Handler.declare_request rpc (Decl.Caller.Request.singleton req_v1);
    Handler.declare_notification rpc (Decl.Both.Notification.caller notif_both);
    Handler.implement_request rpc (Decl.Both.Request.callee trigger) (fun session () ->
      let* resp =
        Session.request
          session
          (Decl.Caller.Request.singleton req_v1)
          (Id.make (Atom "r1"))
          5
      in
      printfn "server got s2c resp: %d" resp;
      let* bad_res =
        Fiber.collect_errors (fun () ->
          Session.request session strict_req_v1 (Id.make (Atom "r2")) (-20))
      in
      (match bad_res with
       | Error [ { Exn_with_backtrace.exn = Response.Error.E err; _ } ] ->
         printfn "server map_resp_result error: %s" (Response.Error.message err)
       | _ -> printfn "server map_resp_result: unexpected");
      let* () =
        match
          Session.prepare_notification session (Decl.Both.Notification.caller notif_both)
        with
        | Error e -> raise (Version_error.E e)
        | Ok staged -> Session.send_notification session staged ("ping", 42)
      in
      Fiber.Ivar.read client_done);
    rpc
  in
  test
    ~init:(init ())
    ~handler
    ~private_menu:
      [ Request (Decl.Both.Request.caller trigger)
      ; Handle_request (req_callee_v2, fun (a, b) -> Fiber.return (a + b))
      ; Handle_notification
          ( Decl.Callee.Notification.singleton notif_v1
          , fun msg ->
              printfn "v1 client got s2c notif: %s" msg;
              Fiber.Ivar.fill client_done () )
      ]
    ~client:(fun client ->
      let+ res = call_caller_exn client (Decl.Both.Request.caller trigger) () in
      match res with
      | Ok () -> ()
      | Error e -> printfn "trigger error: %s" e.message)
    ();
  (* Client.Batch with versioned staged requests and notifications *)
  let batch_req_m = Method.Name.of_string "batch/add" in
  let batch_req_v1 =
    Decl.Spec.Request.create ~method_:batch_req_m ~version:1 ~req:Conv.int ~resp:Conv.int
  in
  let batch_req_v2 =
    Decl.Spec.Request.create
      ~method_:batch_req_m
      ~version:2
      ~req:(Conv.pair Conv.int Conv.int)
      ~resp:Conv.int
  in
  let batch_req_caller =
    Decl.Caller.Request.singleton batch_req_v1
    |> Decl.Caller.Request.map_req ~f:fst
    |> Decl.Caller.Request.add batch_req_v2
  in
  let batch_notif_done = Fiber.Ivar.create () in
  let batch_handler =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc (Decl.Callee.Request.singleton batch_req_v1) (fun _ x ->
      Fiber.return (x * 2));
    Handler.implement_notification
      rpc
      (Decl.Both.Notification.callee notif_both)
      (fun _ (s, n) ->
         printfn "batch server got notif (%s, %d)" s n;
         Fiber.Ivar.fill batch_notif_done ());
    rpc
  in
  test
    ~init:(init ())
    ~handler:batch_handler
    ~private_menu:
      [ Request batch_req_caller
      ; Notification (Decl.Caller.Notification.singleton notif_v1)
      ]
    ~client:(fun client ->
      let* staged_req =
        Client.Versioned.prepare_request client batch_req_caller
        >>| function
        | Ok s -> s
        | Error e -> raise (Version_error.E e)
      in
      let* staged_notif =
        Client.Versioned.prepare_notification
          client
          (Decl.Caller.Notification.singleton notif_v1)
        >>| function
        | Ok s -> s
        | Error e -> raise (Version_error.E e)
      in
      let batch = Client.Batch.create client in
      Client.Batch.notification batch staged_notif "from-batch";
      let* v1, () =
        Fiber.fork_and_join
          (fun () -> Client.Batch.request batch staged_req (3, 99))
          (fun () -> Client.Batch.submit batch)
      in
      let+ () = Fiber.Ivar.read batch_notif_done in
      match v1 with
      | Ok n -> printfn "batch req result: %d" n
      | Error e -> printfn "batch req error: %s" e.message)
    ();
  [%expect
    {|
    server got s2c resp: 15
    server map_resp_result error: server rejected resp
    v1 client got s2c notif: ping
    server: finished.
    batch server got notif (from-batch, 0)
    batch req result: 6
    server: finished.
    |}]
;;

let%expect_test "built-in multi-version Procedures cross-version interop" =
  let module V = Dune_rpc.Versioned.Make (Rpc.Private.Fiber) in
  let run_direct ~menu ~callee ~caller ~handle arg =
    let b = V.Builder.create () in
    V.Builder.implement_request b callee (fun () req -> handle req);
    let h = V.Builder.to_handler b ~menu in
    let staged =
      match Decl.Caller.Request.prepare caller menu with
      | Ok s -> s
      | Error e -> raise (Version_error.E e)
    in
    let call = staged.encode_req arg in
    match
      Scheduler.run
        (Scheduler.create ())
        (V.Handler.handle_request h () (Id.make (Atom "1"), call))
    with
    | Error e -> raise (Response.Error.E e)
    | Ok sexp ->
      (match staged.decode_resp sexp with
       | Ok v -> v
       | Error (Wire e | Conversion e) -> raise (Response.Error.E e))
  in
  let make_menu entries =
    match Menu.of_list entries with
    | Ok m -> m
    | Error _ -> Code_error.raise "unexpected duplicate" []
  in
  (* 1. format: v1 & v2 callers -> current server, and current caller -> v1 server *)
  let format_m = Method.Name.of_string "format" in
  let format_v1 =
    Decl.Spec.Request.create ~method_:format_m ~version:1 ~req:Conv.unit ~resp:Conv.unit
  in
  let format_v2 =
    Decl.Spec.Request.create ~method_:format_m ~version:2 ~req:Path.sexp ~resp:Conv.unit
  in
  let () =
    let handle path =
      printfn
        "current format server saw path=%s"
        (Sexp.to_string (Conv.to_sexp Path.sexp path));
      Fiber.return Build_outcome_with_diagnostics.Success
    in
    let callee = Decl.Both.Request.callee Procedures.Public.format in
    run_direct
      ~menu:(make_menu [ format_m, 1 ])
      ~callee
      ~caller:(Decl.Caller.Request.singleton format_v1)
      ~handle
      ();
    run_direct
      ~menu:(make_menu [ format_m, 2 ])
      ~callee
      ~caller:(Decl.Caller.Request.singleton format_v2)
      ~handle
      (Path.relative Path.dune_root "src")
  in
  let v1_format_handler =
    let rpc = Handler.create ~on_init () in
    Handler.implement_request rpc (Decl.Callee.Request.singleton format_v1) (fun _ () ->
      printfn "v1 format server called";
      Fiber.return ());
    rpc
  in
  test
    ~init:(init ())
    ~handler:v1_format_handler
    ~private_menu:[]
    ~client:(fun client ->
      let+ res =
        call_caller_exn
          client
          (Decl.Both.Request.caller Procedures.Public.format)
          Path.dune_root
      in
      match res with
      | Ok Build_outcome_with_diagnostics.Success ->
        printfn "current format caller on v1 server: Success"
      | Ok (Failure _) -> printfn "unexpected Failure"
      | Error e -> printfn "error: %s" e.message)
    ();
  (* 2. promote_many: v1 caller -> current server *)
  let promote_m = Method.Name.of_string "promote_many" in
  let promote_v1 =
    Decl.Spec.Request.create
      ~method_:promote_m
      ~version:1
      ~req:Files_to_promote.sexp_v1
      ~resp:Build_outcome_with_diagnostics.sexp
  in
  let (_ : Build_outcome_with_diagnostics.t) =
    run_direct
      ~menu:(make_menu [ promote_m, 1 ])
      ~callee:(Decl.Both.Request.callee Procedures.Public.promote_many)
      ~caller:(Decl.Caller.Request.singleton promote_v1)
      ~handle:(fun { Promote_targets.files; matching } ->
        let matching_s =
          match matching with
          | Exact -> "Exact"
          | Prefix -> "Prefix"
        in
        let files_s =
          match files with
          | Files_to_promote.All -> "All"
          | These _ -> "These"
        in
        printfn "promote_many server: matching=%s files=%s" matching_s files_s;
        Fiber.return Build_outcome_with_diagnostics.Success)
      Files_to_promote.All
  in
  (* 3. poll/progress: current client -> v1 server over session *)
  let v1_progress_handler =
    let rpc = Handler.create ~on_init () in
    let sent = ref false in
    Handler.For_tests.implement_poll
      rpc
      (Decl.Callee.Poll.singleton ~name:"progress" ~version:1 ~resp:Progress.sexp_v1)
      ~on_poll:(fun _ ->
        if !sent
        then Fiber.return None
        else (
          sent := true;
          Fiber.return
            (Some
               (Progress.In_progress
                  { complete = 3
                  ; remaining = 2
                  ; failed = 1
                  ; running_jobs = 0
                  ; goals = 0
                  ; run = None
                  ; started_at = None
                  ; action_duration = 0.0
                  }))))
      ~on_cancel:(fun _ -> Fiber.return ());
    rpc
  in
  test
    ~init:(init ())
    ~handler:v1_progress_handler
    ~private_menu:[]
    ~client:(fun client ->
      let* stream = poll_caller_exn client Public.Sub.progress in
      let* ev = Client.Stream.next stream in
      let+ () = Client.Stream.cancel stream in
      match ev with
      | Some (Progress.In_progress { complete; remaining; failed; _ }) ->
        printfn
          "poll/progress current client on v1 server: complete=%d remaining=%d failed=%d"
          complete
          remaining
          failed
      | _ -> printfn "poll/progress: unexpected")
    ();
  [%expect
    {|
    current format server saw path=.
    current format server saw path=./src
    v1 format server called
    current format caller on v1 server: Success
    server: finished.
    promote_many server: matching=Exact files=All
    poll/progress current client on v1 server: complete=3 remaining=2 failed=0
    server: finished.
    |}]
;;
