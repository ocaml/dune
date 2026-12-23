open Stdune

module Sample = struct
  type t =
    { name : string
    ; age : int option
    ; tags : string list
    }

  let tags = Conv.(field "tags" (required (list string)))

  let legacy =
    let open Conv in
    iso
      (record
         (both (field "name" (required string)) (both (field "age" (optional int)) tags)))
      (fun (name, (age, tags)) -> { name; age; tags })
      (fun { name; age; tags } -> name, (age, tags))
  ;;

  let fields =
    let open Conv in
    Record.make (fun name age tags -> { name; age; tags })
    |> Record.field "name" (required string) ~get:(fun { name; _ } -> name)
    |> Record.field "age" (optional int) ~get:(fun { age; _ } -> age)
    |> Record.add tags ~get:(fun { tags; _ } -> tags)
    |> Record.finish
  ;;

  let conv = Conv.record fields
end

let%expect_test "record builder preserves encoding and decoding" =
  let values =
    [ { Sample.name = ""; age = None; tags = [] }
    ; { Sample.name = "a name"; age = Some 42; tags = [ "first"; "second" ] }
    ]
  in
  List.iter values ~f:(fun value ->
    let legacy = Conv.to_sexp Sample.legacy value in
    let current = Conv.to_sexp Sample.conv value in
    print_endline (Sexp.to_string current);
    Printf.printf
      "same encoding: %b; old -> new: %b; new -> old: %b\n"
      (Sexp.equal legacy current)
      (Poly.equal (Conv.of_sexp Sample.conv legacy) (Ok value))
      (Poly.equal (Conv.of_sexp Sample.legacy current) (Ok value)));
  [%expect
    {|
    ((name "") (tags ()))
    same encoding: true; old -> new: true; new -> old: true
    ((age 42) (name "a name") (tags (first second)))
    same encoding: true; old -> new: true; new -> old: true |}]
;;

let%expect_test "record builder preserves errors and field order" =
  let field name value = Sexp.List [ Atom name; value ] in
  let name = field "name" (Atom "sample") in
  let age = field "age" (Atom "42") in
  let tags = field "tags" (List []) in
  let inputs : Sexp.t list =
    [ List [ name; age; tags ]
    ; List [ tags; age; name ]
    ; List [ name; tags ]
    ; List [ name; tags; field "extra" (Atom "unexpected") ]
    ; List [ name; name; tags ]
    ; List [ tags ]
    ; List [ name ]
    ; List [ name; field "age" (Atom "invalid"); tags ]
    ; List [ name; age; field "tags" (Atom "invalid") ]
    ; List [ name; field "age" (Atom "invalid"); field "tags" (Atom "invalid") ]
    ; List [ field "name" (List []); tags ]
    ; List [ List [ Atom "name" ]; tags ]
    ; List []
    ; Atom "not a record"
    ]
  in
  let agrees =
    List.for_all inputs ~f:(fun sexp ->
      Poly.equal (Conv.of_sexp Sample.legacy sexp) (Conv.of_sexp Sample.conv sexp))
  in
  Printf.printf "all %d results agree: %b\n" (List.length inputs) agrees;
  [%expect {| all 14 results agree: true |}]
;;

let%expect_test "record builder composes flattened field groups" =
  let fields =
    let open Conv in
    Record.make (fun sample id -> sample, id)
    |> Record.add Sample.fields ~get:fst
    |> Record.field "id" (required int) ~get:snd
    |> Record.finish
  in
  let value = { Sample.name = "sample"; age = None; tags = [] }, 7 in
  let conv = Conv.record fields in
  let sexp = Conv.to_sexp conv value in
  print_endline (Sexp.to_string sexp);
  Printf.printf "round trip: %b\n" (Poly.equal (Conv.of_sexp conv sexp) (Ok value));
  [%expect
    {|
    ((id 7) (name sample) (tags ()))
    round trip: true |}]
;;

let%expect_test "empty record builder" =
  let conv = Conv.(record (Record.finish (Record.make ()))) in
  Conv.to_sexp conv () |> Sexp.to_string |> print_endline;
  Printf.printf
    "empty record: %b; extra fields rejected: %b\n"
    (Poly.equal (Conv.of_sexp conv (List [])) (Ok ()))
    (Result.is_error (Conv.of_sexp conv (Sexp.record [ "extra", Atom "value" ])));
  [%expect
    {|
    ()
    empty record: true; extra fields rejected: true |}]
;;

module Large = struct
  type t =
    { a : int
    ; b : int
    ; c : int
    ; d : int
    ; e : int
    ; f : int
    ; g : int
    ; h : int
    ; i : int
    }

  let conv =
    let open Conv in
    record
      (Record.make (fun a b c d e f g h i -> { a; b; c; d; e; f; g; h; i })
       |> Record.field "a" (required int) ~get:(fun { a; _ } -> a)
       |> Record.field "b" (required int) ~get:(fun { b; _ } -> b)
       |> Record.field "c" (required int) ~get:(fun { c; _ } -> c)
       |> Record.field "d" (required int) ~get:(fun { d; _ } -> d)
       |> Record.field "e" (required int) ~get:(fun { e; _ } -> e)
       |> Record.field "f" (required int) ~get:(fun { f; _ } -> f)
       |> Record.field "g" (required int) ~get:(fun { g; _ } -> g)
       |> Record.field "h" (required int) ~get:(fun { h; _ } -> h)
       |> Record.field "i" (required int) ~get:(fun { i; _ } -> i)
       |> Record.finish)
  ;;
end

let%expect_test "record builder is not limited to eight fields" =
  let value = { Large.a = 1; b = 2; c = 3; d = 4; e = 5; f = 6; g = 7; h = 8; i = 9 } in
  let sexp = Conv.to_sexp Large.conv value in
  print_endline (Sexp.to_string sexp);
  Printf.printf "round trip: %b\n" (Poly.equal (Conv.of_sexp Large.conv sexp) (Ok value));
  [%expect
    {|
    ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8) (i 9))
    round trip: true |}]
;;

module Tree = struct
  type t =
    { label : string
    ; children : t list
    }

  let conv () =
    Conv.fixpoint (fun tree ->
      let open Conv in
      record
        (Record.make (fun label children -> { label; children })
         |> Record.field "label" (required string) ~get:(fun { label; _ } -> label)
         |> Record.field
              "children"
              (required (list tree))
              ~get:(fun { children; _ } -> children)
         |> Record.finish))
  ;;
end

let%expect_test "recursive record builder and digest" =
  let conv = Tree.conv () in
  let value = { Tree.label = "root"; children = [ { label = "leaf"; children = [] } ] } in
  let sexp = Conv.to_sexp conv value in
  print_endline (Sexp.to_string sexp);
  Printf.printf
    "round trip: %b; independently constructed digests agree: %b\n"
    (Poly.equal (Conv.of_sexp conv sexp) (Ok value))
    (Sexp.equal (Conv.sexp_for_digest conv) (Conv.sexp_for_digest (Tree.conv ())));
  Conv.sexp_for_digest conv |> Sexp.to_string |> print_endline;
  [%expect
    {|
    ((children (((children ()) (label leaf)))) (label root))
    round trip: true; independently constructed digests agree: true
    (Fixpoint (Record (Fields (Field children (Required (List (Recurse 0)))) (Field label (Required String))))) |}]
;;

let%expect_test "Pid.conv validates positive pids" =
  let valid = Pid.of_int_exn 42 in
  Conv.to_sexp Pid.conv valid |> Sexp.to_string |> print_endline;
  List.iter [ "42"; "1"; "0"; "-1" ] ~f:(fun input ->
    let result =
      match Conv.of_sexp Pid.conv (Sexp.Atom input) with
      | Ok pid -> Dyn.Variant ("Ok", [ Pid.to_dyn pid ])
      | Error (Parse_error _ as err) ->
        Dyn.Variant ("Parse_error", [ Conv.dyn_of_error err ])
    in
    Printf.printf "%s -> %s\n" input (Dyn.to_string result));
  [%expect
    {|
    42
    42 -> Ok (pid 42)
    1 -> Ok (pid 1)
    0 -> Parse_error { message = "pid must be positive"; payload = [ ("pid", "0") ] }
    -1 -> Parse_error { message = "pid must be positive"; payload = [ ("pid", "-1") ] }
    |}]
;;

let%expect_test "records exceeding small field threshold round-trip and report errors" =
  let fields =
    let open Conv in
    let f n = field (Printf.sprintf "f%02d" n) (required int) in
    let g4 a b c d = both (both (f a) (f b)) (both (f c) (f d)) in
    both
      (both (both (g4 1 2 3 4) (g4 5 6 7 8)) (both (g4 9 10 11 12) (g4 13 14 15 16)))
      (f 17)
  in
  let conv = Conv.record fields in
  let value =
    ( ((((1, 2), (3, 4)), ((5, 6), (7, 8))), (((9, 10), (11, 12)), ((13, 14), (15, 16))))
    , 17 )
  in
  let sexp = Conv.to_sexp conv value in
  Printf.printf "round trip: %b\n" (Poly.equal (Conv.of_sexp conv sexp) (Ok value));
  let entries =
    match sexp with
    | Sexp.List xs -> xs
    | Atom _ -> assert false
  in
  let show_err res =
    match res with
    | Ok _ -> "Ok"
    | Error err -> Dyn.to_string (Conv.dyn_of_error err)
  in
  Printf.printf
    "extra: %s\n"
    (show_err
       (Conv.of_sexp conv (Sexp.List (Sexp.List [ Atom "zzz"; Atom "0" ] :: entries))));
  Printf.printf
    "dup: %s\n"
    (show_err (Conv.of_sexp conv (Sexp.List (List.hd entries :: entries))));
  Printf.printf
    "missing: %s\n"
    (show_err
       (Conv.of_sexp
          conv
          (Sexp.List (Sexp.List [ Atom "zzz"; Atom "0" ] :: List.tl entries))));
  Printf.printf
    "malformed: %s\n"
    (show_err (Conv.of_sexp conv (Sexp.List (entries @ [ Sexp.Atom "bad" ]))));
  Printf.printf
    "dup+malformed: %s\n"
    (show_err
       (Conv.of_sexp
          conv
          (Sexp.List ((List.hd entries :: entries) @ [ Sexp.Atom "bad" ]))));
  [%expect
    {|
    round trip: true
    extra: { message = "unexpected fields"
    ; payload = [ ("unparsed", [ [ "zzz"; "0" ] ]) ]
    }
    dup: { message = "duplicate fields"; payload = [ ("field", "f01") ] }
    missing: { message = "missing required field"; payload = [ ("name", "f01") ] }
    malformed: { message = "unable to read field"; payload = [] }
    dup+malformed: { message = "unable to read field"; payload = [] }
    |}]
;;

let%expect_test
    "sexp_for_digest normalizes iso, record builders, field order, enum, and sum"
  =
  let same label a b =
    Printf.printf
      "%s: %b\n"
      label
      (Sexp.equal (Conv.sexp_for_digest a) (Conv.sexp_for_digest b))
  in
  same "iso vs plain" (Conv.iso Conv.string Fun.id Fun.id) Conv.string;
  same "iso_result vs plain" (Conv.iso_result Conv.int Result.ok Fun.id) Conv.int;
  same "record legacy vs builder" Sample.legacy Sample.conv;
  let reordered =
    let open Conv in
    record
      (Record.make (fun tags name age -> { Sample.name; age; tags })
       |> Record.add Sample.tags ~get:(fun { Sample.tags; _ } -> tags)
       |> Record.field "name" (required string) ~get:(fun { Sample.name; _ } -> name)
       |> Record.field "age" (optional int) ~get:(fun { Sample.age; _ } -> age)
       |> Record.finish)
  in
  same "reordered record fields" Sample.conv reordered;
  same "reordered enum" (Conv.enum [ "a", `A; "b", `B ]) (Conv.enum [ "b", `B; "a", `A ]);
  let sum_ab =
    let open Conv in
    let a = constr "a" int (fun x -> `A x) in
    let b = constr "b" string (fun x -> `B x) in
    sum
      [ econstr a; econstr b ]
      (function
        | `A x -> case x a
        | `B x -> case x b)
  in
  let sum_ba =
    let open Conv in
    let a = constr "a" int (fun x -> `A x) in
    let b = constr "b" string (fun x -> `B x) in
    sum
      [ econstr b; econstr a ]
      (function
        | `A x -> case x a
        | `B x -> case x b)
  in
  same "reordered sum" sum_ab sum_ba;
  same "different primitive" Conv.int Conv.string;
  let different_field =
    let open Conv in
    record
      (Record.make (fun name age tags -> { Sample.name; age = Some age; tags })
       |> Record.field "name" (required string) ~get:(fun { Sample.name; _ } -> name)
       |> Record.field "age" (required int) ~get:(fun { Sample.age; _ } ->
         Option.value_exn age)
       |> Record.add Sample.tags ~get:(fun { Sample.tags; _ } -> tags)
       |> Record.finish)
  in
  same "optional vs required field" Sample.conv different_field;
  Conv.sexp_for_digest Sample.conv |> Sexp.to_string |> print_endline;
  [%expect
    {|
    iso vs plain: true
    iso_result vs plain: false
    record legacy vs builder: true
    reordered record fields: true
    reordered enum: true
    reordered sum: true
    different primitive: false
    optional vs required field: false
    (Record (Fields (Field age (Optional Int)) (Field name (Required String)) (Field tags (Required (List String)))))
    |}]
;;
