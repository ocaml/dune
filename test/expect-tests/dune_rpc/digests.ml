open Stdune
module Dune_rpc = Dune_rpc.Private
open Dune_rpc

let () = Printexc.record_backtrace false

let conv_to_digest_sexp sexp =
  let s = Sexp.to_string sexp in
  if String.length s < 32 then s else Stdlib.Digest.to_hex (Stdlib.Digest.string s)
;;

let print_shapes shapes =
  let current_method = ref None in
  List.iter shapes ~f:(fun ({ Decl.Description.method_; version }, shape) ->
    (match !current_method with
     | Some prev when Method.Name.equal prev method_ -> ()
     | _ ->
       current_method := Some method_;
       Printf.printf "%s\n" (Method.Name.to_string method_));
    match shape with
    | Decl.Shape.Request { req; resp } ->
      Printf.printf
        "  Version %d:\n    Request: %s\n    Response: %s\n"
        version
        (conv_to_digest_sexp req)
        (conv_to_digest_sexp resp)
    | Decl.Shape.Notification { payload } ->
      Printf.printf
        "  Version %d:\n    Payload: %s\n"
        version
        (conv_to_digest_sexp payload))
;;

let%expect_test "sexp_for_digest" =
  let print_sexp_for_digest conv =
    Pp.to_fmt Format.std_formatter (Sexp.pp (Conv.sexp_for_digest conv))
  in
  print_sexp_for_digest
    (Conv.Record.make (fun a b c d e -> a, b, c, d, e)
     |> Conv.Record.field "a" (Conv.required Conv.string) ~get:(fun (a, _, _, _, _) -> a)
     |> Conv.Record.field "b" (Conv.optional Conv.int) ~get:(fun (_, b, _, _, _) -> b)
     |> Conv.Record.field "c" (Conv.required Conv.float) ~get:(fun (_, _, c, _, _) -> c)
     |> Conv.Record.field "d" (Conv.required Conv.unit) ~get:(fun (_, _, _, d, _) -> d)
     |> Conv.Record.field "e" (Conv.optional Conv.char) ~get:(fun (_, _, _, _, e) -> e)
     |> Conv.Record.finish);
  [%expect
    {|
    (Fields
     (Field a (Required String))
     (Field b (Optional Int))
     (Field c (Required Float))
     (Field d (Required Unit))
     (Field e (Optional Char)))
    |}];
  print_sexp_for_digest (Conv.iso Conv.sexp (fun x -> x) (fun x -> x));
  [%expect {| Sexp |}];
  let list_conv inner =
    Conv.fixpoint (fun conv ->
      let nil = Conv.constr "nil" Conv.unit (fun () -> []) in
      let cons = Conv.constr "cons" (Conv.pair inner conv) (fun (x, xs) -> x :: xs) in
      Conv.sum
        [ Conv.econstr nil; Conv.econstr cons ]
        (function
          | [] -> Conv.case () nil
          | x :: xs -> Conv.case (x, xs) cons))
  in
  print_sexp_for_digest (list_conv Conv.int);
  [%expect {| (Fixpoint (Sum (cons (Pair Int (Recurse 0))) (nil Unit))) |}];
  print_sexp_for_digest (list_conv (list_conv Conv.int));
  (* Recursion uses De Bruijn indices because we want equal structures to
     produce the same digest. *)
  [%expect
    {|
    (Fixpoint
     (Sum
      (cons
       (Pair
        (Fixpoint (Sum (cons (Pair Int (Recurse 0))) (nil Unit)))
        (Recurse 0)))
      (nil Unit)))
    |}]
;;

let%expect_test "print digests for all declared RPCs" =
  List.iter Procedures.Builtin.all ~f:(fun proc ->
    match proc with
    | Procedures.Builtin.Request proc ->
      Decl.Both.Request.callee proc |> Decl.Callee.Request.shapes_exn |> print_shapes
    | Procedures.Builtin.Notification proc ->
      Decl.Both.Notification.callee proc
      |> Decl.Callee.Notification.shapes_exn
      |> print_shapes);
  [%expect
    {|
    ping
      Version 1:
        Request: Unit
        Response: Unit
    diagnostics
      Version 1:
        Request: Unit
        Response: 3fb80fab71f55198d234da18b8d77735
      Version 2:
        Request: Unit
        Response: 0d31d4e1b12320445349c6b4af9627ef
    shutdown
      Version 1:
        Payload: Unit
    format
      Version 1:
        Request: Unit
        Response: Unit
      Version 2:
        Request: String
        Response: Unit
      Version 3:
        Request: String
        Response: efdfcb4b1dcadcc375a297a1006c33e0
    flush-file-watcher
      Version 1:
        Request: Unit
        Response: 98826a6b5a3a42b3347981d3f54e2857
    format-dune-file
      Version 1:
        Request: f96c7a8a42deb7ee8d6527957da5eae6
        Response: String
    promote
      Version 1:
        Request: String
        Response: Unit
    promote_many
      Version 1:
        Request: (List String)
        Response: efdfcb4b1dcadcc375a297a1006c33e0
      Version 2:
        Request: be7794f8df60cc7825225eab0b84673c
        Response: efdfcb4b1dcadcc375a297a1006c33e0
      Version 3:
        Request: 3dc828d031fa736d4b0d9ad42fe372b0
        Response: efdfcb4b1dcadcc375a297a1006c33e0
    pending_promotions
      Version 1:
        Request: Unit
        Response: 6b05703f211a47a27dbca8663c90be95
    build_dir
      Version 1:
        Request: Unit
        Response: String
    runtest
      Version 1:
        Request: (List String)
        Response: efdfcb4b1dcadcc375a297a1006c33e0
    server_info
      Version 1:
        Request: Unit
        Response: 8ef1f5d2296ee275bbcd609a84ad8282
    get-concurrency
      Version 1:
        Request: Unit
        Response: Int
    set-concurrency
      Version 1:
        Request: Int
        Response: Int
    build
      Version 1:
        Request: (List String)
        Response: 8474642399e8a1da1944ba61cb7925bb
      Version 2:
        Request: (List String)
        Response: efdfcb4b1dcadcc375a297a1006c33e0
    cancel-request
      Version 1:
        Payload: Sexp
    job_output
      Version 1:
        Request: e32ac4f50e589b172495bd05ae68d492
        Response: d9bd22664b532c1d1dcfc35001c391a2
    dap/initialize
      Version 1:
        Request: String
        Response: 61b132ee6e87668402771ab8a355006c
    dap/build-deps
      Version 1:
        Request: 50bedaa1c9927b982dd53f721d7ebc67
        Response: (Sum (None Unit) (Some String))
    notify/abort
      Version 1:
        Payload: 4498a63355ffa4a48aa5ec220d553568
    notify/log
      Version 1:
        Payload: 4498a63355ffa4a48aa5ec220d553568
    poll/running-jobs
      Version 1:
        Request: Sexp
        Response: 817a0771d4ce795ed4cc4af29a001ddc
    poll/diagnostic
      Version 1:
        Request: Sexp
        Response: 34fc108c16cae7ade9b150b9c5473b72
      Version 2:
        Request: Sexp
        Response: 6351dd2dbdf651bd40e644e2cda25337
    poll/progress
      Version 1:
        Request: Sexp
        Response: 340f7714c7bedaacd3e88429fdd3062f
      Version 2:
        Request: Sexp
        Response: f9a8a2ee4cbfcc53a12144599ab7f8bd
      Version 3:
        Request: Sexp
        Response: 4b50e2e12ed7b1a1555eb76cba66d16d
    cancel-poll/running-jobs
      Version 1:
        Payload: Sexp
    cancel-poll/diagnostic
      Version 1:
        Payload: Sexp
    cancel-poll/progress
      Version 1:
        Payload: Sexp
    |}]
;;
