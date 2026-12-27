open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module Io_buffer = Rpc.Private.Io_buffer

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 1_500
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

module Io_ops = struct
  type csexp =
    | Atom of string
    | List of csexp list
  [@@deriving sexp_of]

  type op =
    | Write_raw of string
    | Write_csexps of csexp list
    | Read of int
    | Read_into_buf of int
    | Resize of int
  [@@deriving sexp_of]

  type t =
    { init_size : int
    ; ops : op list
    }
  [@@deriving sexp_of]

  let rec gen_csexp depth =
    let gen_atom =
      let* len =
        Gen.weighted_union
          [ 6.0, Gen.int_uniform_inclusive 0 15
          ; 2.0, Gen.of_list [ 0; 1; 9; 10; 11; 99; 100; 999; 1000 ]
          ; 0.3, Gen.of_list [ 9999; 10000; 70000 ]
          ]
      in
      let+ c = Gen.of_list [ 'a'; 'b'; '\000'; ':'; '('; ')' ] in
      String.make len c
    in
    if depth = 0
    then Gen.map gen_atom ~f:(fun s -> Atom s)
    else
      Gen.weighted_union
        [ 3.0, Gen.map gen_atom ~f:(fun s -> Atom s)
        ; ( 2.0
          , let* n = Gen.int_uniform_inclusive 0 3 in
            Gen.list_with_length ~length:n (gen_csexp (depth - 1))
            |> Gen.map ~f:(fun xs -> List xs) )
        ]
  ;;

  let gen_op =
    Gen.weighted_union
      [ ( 3.0
        , let* len =
            Gen.weighted_union
              [ 6.0, Gen.int_uniform_inclusive 0 40; 0.5, Gen.of_list [ 4096; 65536 ] ]
          in
          let+ c = Gen.char_alphanum in
          Write_raw (String.make len c) )
      ; ( 3.0
        , let* n = Gen.int_uniform_inclusive 0 3 in
          let+ xs = Gen.list_with_length ~length:n (gen_csexp 2) in
          Write_csexps xs )
      ; 3.0, Gen.map (Gen.int_uniform_inclusive 0 500) ~f:(fun n -> Read n)
      ; 3.0, Gen.map (Gen.int_uniform_inclusive 0 500) ~f:(fun n -> Read_into_buf n)
      ; ( 1.0
        , Gen.weighted_union
            [ 4.0, Gen.int_uniform_inclusive 0 80
            ; 1.0, Gen.of_list [ 65535; 65536; 70000 ]
            ]
          |> Gen.map ~f:(fun n -> Resize n) )
      ]
  ;;

  let quickcheck_generator =
    let* init_size = Gen.of_list [ 0; 1; 4; 16; 64 ] in
    let* n = Gen.int_uniform_inclusive 1 20 in
    let+ ops = Gen.list_with_length ~length:n gen_op in
    { init_size; ops }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { init_size; ops } ->
      Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) ops
      |> Sequence.map ~f:(fun ops' -> { init_size; ops = ops' }))
  ;;
end

let rec to_csexp = function
  | Io_ops.Atom s -> Csexp.Atom s
  | List xs -> Csexp.List (List.map xs ~f:to_csexp)
;;

let assert_code_error f =
  match f () with
  | () -> assert false
  | exception Stdune.Code_error.E _ -> ()
;;

let%quick_test
    ("Rpc.Io_buffer stateful operations match reference string queue"
     [@config quick_test_config])
  =
  fun ({ init_size; ops } : Io_ops.t) ->
  let buf = Io_buffer.create ~size:init_size in
  let model = ref "" in
  let check_invariants () =
    assert (Int.equal (Io_buffer.length buf) (String.length !model));
    if String.is_empty !model
    then (
      assert (Int.equal (Io_buffer.pos buf) 0);
      assert (Int.equal (Io_buffer.write_pos buf) 0));
    let actual =
      Bytes.To_string.sub
        (Io_buffer.bytes buf)
        ~pos:(Io_buffer.pos buf)
        ~len:(Io_buffer.length buf)
    in
    assert (String.equal actual !model)
  in
  check_invariants ();
  List.iter ops ~f:(fun op ->
    (match op with
     | Write_raw s ->
       let len = String.length s in
       Io_buffer.maybe_resize_to_fit buf len;
       assert (Io_buffer.max_write_len buf >= len);
       Stdlib.Bytes.blit_string s 0 (Io_buffer.bytes buf) (Io_buffer.write_pos buf) len;
       Io_buffer.commit_write buf ~len;
       model := !model ^ s
     | Write_csexps xs ->
       let csexps = List.map xs ~f:to_csexp in
       Io_buffer.write_csexps buf csexps;
       let serialized = List.map csexps ~f:Csexp.to_string |> String.concat ~sep:"" in
       model := !model ^ serialized
     | Read n ->
       let n = Int.min n (String.length !model) in
       Io_buffer.read buf n;
       model := String.drop_prefix !model n
     | Read_into_buf max_len ->
       (* Append onto a non-empty Buffer to verify existing contents are preserved *)
       let out = Buffer.create 32 in
       let prefix = "PREFIX:" in
       Buffer.add_string out prefix;
       let got = Io_buffer.read_into_buffer buf out ~max_len in
       let expected_len = Int.min max_len (String.length !model) in
       assert (Int.equal got expected_len);
       assert (
         String.equal (Buffer.contents out) (prefix ^ String.prefix !model expected_len));
       model := String.drop_prefix !model expected_len
     | Resize n ->
       Io_buffer.maybe_resize_to_fit buf n;
       assert (Io_buffer.max_write_len buf >= n));
    check_invariants ());
  (* Boundary guards raise Code_error without corrupting state *)
  assert_code_error (fun () -> Io_buffer.read buf (Io_buffer.length buf + 1));
  assert_code_error (fun () -> Io_buffer.read buf (-1));
  assert_code_error (fun () ->
    Io_buffer.commit_write buf ~len:(Io_buffer.max_write_len buf + 1));
  assert_code_error (fun () -> Io_buffer.commit_write buf ~len:(-1));
  assert_code_error (fun () -> Io_buffer.maybe_resize_to_fit buf (-1));
  assert_code_error (fun () ->
    ignore (Io_buffer.read_into_buffer buf (Buffer.create 0) ~max_len:(-1) : int));
  check_invariants ()
;;
