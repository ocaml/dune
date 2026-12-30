open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module SBytes = Stdune.Bytes
module SString = Stdune.String

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 10_000
  ; sizes = Sequence.cycle_list_exn (List.init 24 ~f:Fn.id)
  }
;;

let keyword_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 2_000
  ; sizes = Sequence.cycle_list_exn (List.init 24 ~f:Fn.id)
  }
;;

let char_of_code code = Char.of_int_exn (code land 0xff)
let xor_char c mask = char_of_code (Char.to_int c lxor mask)

let gen_any_byte =
  Gen.weighted_union
    [ 6.0, Gen.char_uniform_inclusive '\000' '\255'
    ; 2.0, Gen.of_list [ '\000'; '\001'; '\002'; '\127'; '\128'; '\129'; '\254'; '\255' ]
    ; 2.0, Gen.char_print
    ]
;;

let gen_slice_len =
  Gen.weighted_union
    [ 5.0, Gen.int_uniform_inclusive 0 20
    ; 3.0, Gen.int_uniform_inclusive 21 64
    ; 1.0, Gen.int_uniform_inclusive 65 130
    ]
;;

let gen_pad_len = Gen.int_uniform_inclusive 0 15

let gen_string_of_len ~len char_gen =
  Gen.list_with_length ~length:len char_gen |> Gen.map ~f:String.of_char_list
;;

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let gen_string_with_len gen_len char_gen =
  let* len = gen_len in
  gen_string_of_len ~len char_gen
;;

module Slice = struct
  type t =
    { prefix : string
    ; body : string
    ; suffix : string
    }
  [@@deriving sexp_of]

  let to_bytes_range { prefix; body; suffix } =
    let data = Stdlib.Bytes.of_string (prefix ^ body ^ suffix) in
    let pos = String.length prefix in
    let len = String.length body in
    data, pos, len
  ;;

  let gen ~pad_char ~body_char =
    let* prefix = gen_string_with_len gen_pad_len pad_char in
    let* body = gen_string_with_len gen_slice_len body_char in
    let+ suffix = gen_string_with_len gen_pad_len pad_char in
    { prefix; body; suffix }
  ;;

  let shrink =
    Shrink.create (fun { prefix; body; suffix } ->
      let shrink_str s = Shrink.shrink quickcheck_shrinker_string s in
      Sequence.append
        (Sequence.map (shrink_str body) ~f:(fun body -> { prefix; body; suffix }))
        (Sequence.append
           (Sequence.map (shrink_str prefix) ~f:(fun prefix -> { prefix; body; suffix }))
           (Sequence.map (shrink_str suffix) ~f:(fun suffix -> { prefix; body; suffix }))))
  ;;
end

let gen_swar_char_for c =
  Gen.weighted_union
    [ 3.0, Gen.return c
    ; 3.0, Gen.return (xor_char c 1)
    ; ( 2.0
      , Gen.of_list
          [ xor_char c 2
          ; xor_char c 0x7f
          ; xor_char c 0x80
          ; xor_char c 0x81
          ; xor_char c 0xff
          ] )
    ; 1.0, Gen.of_list [ '\000'; '\001'; '\127'; '\128'; '\254'; '\255' ]
    ; 3.0, Gen.char_uniform_inclusive '\000' '\255'
    ]
;;

let gen_swar_body_for c =
  let char_gen = gen_swar_char_for c in
  Gen.weighted_union
    [ 4.0, gen_string_with_len gen_slice_len char_gen
    ; ( 3.0
      , let* len = gen_slice_len in
        let pair_gen =
          Gen.weighted_union
            [ 3.0, Gen.return (String.of_char_list [ c; xor_char c 1 ])
            ; 3.0, Gen.return (String.of_char_list [ xor_char c 1; c ])
            ; 2.0, Gen.return (String.of_char_list [ c; xor_char c 1; xor_char c 1 ])
            ; 2.0, Gen.map char_gen ~f:String.of_char
            ]
        in
        let+ chunks = Gen.list_with_length ~length:((len + 1) / 2) pair_gen in
        let s = String.concat chunks in
        if String.length s > len then String.prefix s len else s )
    ; 1.0, gen_string_with_len gen_slice_len gen_any_byte
    ]
;;

module Single_char_case = struct
  type t =
    { slice : Slice.t
    ; target : char
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* target = gen_any_byte in
    let pad_char =
      Gen.weighted_union [ 3.0, Gen.return target; 2.0, gen_swar_char_for target ]
    in
    let* prefix = gen_string_with_len gen_pad_len pad_char in
    let* body = gen_swar_body_for target in
    let+ suffix = gen_string_with_len gen_pad_len pad_char in
    { slice = { prefix; body; suffix }; target }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { slice; target } ->
      Sequence.map (Shrink.shrink Slice.shrink slice) ~f:(fun slice -> { slice; target }))
  ;;
end

let ref_index_in_range bytes ~pos ~len target =
  let stop = pos + len in
  let rec loop i =
    if i >= stop
    then -1
    else if Char.equal (Stdlib.Bytes.get bytes i) target
    then i
    else loop (i + 1)
  in
  loop pos
;;

let ref_rindex_in_range bytes ~pos ~len target =
  let rec loop i =
    if i < pos
    then -1
    else if Char.equal (Stdlib.Bytes.get bytes i) target
    then i
    else loop (i - 1)
  in
  loop (pos + len - 1)
;;

let ref_count_in_range bytes ~pos ~len target =
  let count = ref 0 in
  for i = pos to pos + len - 1 do
    if Char.equal (Stdlib.Bytes.get bytes i) target then Int.incr count
  done;
  !count
;;

let%quick_test ("index_in_range_unchecked matches reference" [@config quick_test_config]) =
  fun ({ slice; target } : Single_char_case.t) ->
  let bytes, pos, len = Slice.to_bytes_range slice in
  let actual = SBytes.index_in_range_unchecked bytes ~pos ~len target in
  let expected = ref_index_in_range bytes ~pos ~len target in
  assert (Int.equal actual expected)
;;

let%quick_test ("rindex_in_range_unchecked matches reference" [@config quick_test_config])
  =
  fun ({ slice; target } : Single_char_case.t) ->
  let bytes, pos, len = Slice.to_bytes_range slice in
  let actual = SBytes.rindex_in_range_unchecked bytes ~pos ~len target in
  let expected = ref_rindex_in_range bytes ~pos ~len target in
  assert (Int.equal actual expected)
;;

let%quick_test ("count_in_range_unchecked matches reference" [@config quick_test_config]) =
  fun ({ slice; target } : Single_char_case.t) ->
  let bytes, pos, len = Slice.to_bytes_range slice in
  let actual = SBytes.count_in_range_unchecked bytes ~pos ~len target in
  let expected = ref_count_in_range bytes ~pos ~len target in
  assert (Int.equal actual expected)
;;

module Any3_case = struct
  type t =
    { slice : Slice.t
    ; c0 : char
    ; c1 : char
    ; c2 : char
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* c0 = gen_any_byte in
    let* c1 = Gen.weighted_union [ 5.0, gen_any_byte; 1.0, Gen.return c0 ] in
    let* c2 =
      Gen.weighted_union [ 5.0, gen_any_byte; 1.0, Gen.return c0; 1.0, Gen.return c1 ]
    in
    let near_miss =
      Gen.of_list
        [ xor_char c0 1
        ; xor_char c1 1
        ; xor_char c2 1
        ; xor_char c0 0x80
        ; xor_char c1 0x80
        ; xor_char c2 0x80
        ; '\000'
        ; '\001'
        ; '\127'
        ; '\128'
        ; '\255'
        ]
    in
    let hit = Gen.of_list [ c0; c1; c2 ] in
    let body_char =
      Gen.weighted_union
        [ 5.0, near_miss; 5.0, Gen.char_uniform_inclusive '\000' '\255'; 1.0, hit ]
    in
    let pad_char = Gen.weighted_union [ 3.0, hit; 2.0, near_miss ] in
    let+ slice = Slice.gen ~pad_char ~body_char in
    { slice; c0; c1; c2 }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { slice; c0; c1; c2 } ->
      Sequence.map (Shrink.shrink Slice.shrink slice) ~f:(fun slice ->
        { slice; c0; c1; c2 }))
  ;;
end

let ref_index_any3 bytes ~pos ~len c0 c1 c2 =
  let stop = pos + len in
  let rec loop i =
    if i >= stop
    then -1
    else (
      let c = Stdlib.Bytes.get bytes i in
      if Char.equal c c0 || Char.equal c c1 || Char.equal c c2 then i else loop (i + 1))
  in
  loop pos
;;

let%quick_test ("index_any3_unchecked matches reference" [@config quick_test_config]) =
  fun ({ slice; c0; c1; c2 } : Any3_case.t) ->
  let bytes, pos, len = Slice.to_bytes_range slice in
  let actual = SBytes.index_any3_unchecked bytes ~pos ~len c0 c1 c2 in
  let expected = ref_index_any3 bytes ~pos ~len c0 c1 c2 in
  assert (Int.equal actual expected)
;;

module Ascii_set_case = struct
  type t =
    { slice : Slice.t
    ; membership : bool array
    }
  [@@deriving sexp_of]

  let gen_membership =
    let* density = Gen.of_list [ 0; 1; 2; 3; 4 ] in
    let gen_bit =
      match density with
      | 0 -> Gen.return false
      | 1 -> Gen.return true
      | 2 -> Gen.weighted_union [ 1.0, Gen.return true; 3.0, Gen.return false ]
      | 3 -> Gen.weighted_union [ 3.0, Gen.return true; 1.0, Gen.return false ]
      | _ -> Gen.bool
    in
    Gen.list_with_length ~length:256 gen_bit |> Gen.map ~f:Array.of_list
  ;;

  let quickcheck_generator =
    let* membership = gen_membership in
    let in_ascii =
      List.init 128 ~f:Fn.id
      |> List.filter ~f:(fun i -> membership.(i))
      |> List.map ~f:Char.of_int_exn
    in
    let out_ascii =
      List.init 128 ~f:Fn.id
      |> List.filter ~f:(fun i -> not membership.(i))
      |> List.map ~f:Char.of_int_exn
    in
    let non_ascii = Gen.char_uniform_inclusive '\128' '\255' in
    let gen_in =
      match in_ascii with
      | [] -> gen_any_byte
      | xs -> Gen.of_list xs
    in
    let gen_out =
      match out_ascii with
      | [] -> non_ascii
      | xs -> Gen.weighted_union [ 2.0, Gen.of_list xs; 1.0, non_ascii ]
    in
    let* body =
      Gen.weighted_union
        [ 3.0, gen_string_with_len gen_slice_len gen_in
        ; ( 4.0
          , let* lead = gen_string_with_len gen_slice_len gen_in in
            let* stop = gen_out in
            let+ tail =
              gen_string_with_len
                (Gen.int_uniform_inclusive 0 16)
                (Gen.weighted_union [ 2.0, gen_in; 1.0, gen_out ])
            in
            lead ^ String.of_char stop ^ tail )
        ; 2.0, gen_string_with_len gen_slice_len gen_any_byte
        ]
    in
    let pad_char = Gen.weighted_union [ 2.0, gen_in; 2.0, gen_out ] in
    let* prefix = gen_string_with_len gen_pad_len pad_char in
    let+ suffix = gen_string_with_len gen_pad_len pad_char in
    { slice = { prefix; body; suffix }; membership }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { slice; membership } ->
      Sequence.map (Shrink.shrink Slice.shrink slice) ~f:(fun slice ->
        { slice; membership }))
  ;;
end

let%quick_test
    ("Ascii_set skip and sub_string_if match reference" [@config quick_test_config])
  =
  fun ({ slice; membership } : Ascii_set_case.t) ->
  let set = SBytes.Ascii_set.of_predicate (fun c -> membership.(Char.to_int c)) in
  let in_set c =
    let code = Char.to_int c in
    code < 128 && membership.(code)
  in
  let bytes, pos, len = Slice.to_bytes_range slice in
  let stop = pos + len in
  let expected_skip =
    let rec loop i =
      if i < stop && in_set (Stdlib.Bytes.get bytes i) then loop (i + 1) else i
    in
    loop pos
  in
  let actual_skip = SBytes.skip_while_ascii_set_unchecked bytes ~pos ~len set in
  assert (Int.equal actual_skip expected_skip);
  let expected_sub =
    if len > 0 && expected_skip = stop then Stdlib.Bytes.sub_string bytes pos len else ""
  in
  let actual_sub = SBytes.sub_string_if_ascii_set_unchecked bytes ~pos ~len set in
  assert (String.equal actual_sub expected_sub);
  (* Mutate [bytes] to ensure [actual_sub] is an independent copy. *)
  if len > 0
  then (
    Stdlib.Bytes.set bytes pos (xor_char (Stdlib.Bytes.get bytes pos) 0xff);
    assert (String.equal actual_sub expected_sub))
;;

module Equal_case = struct
  type t =
    { slice : Slice.t
    ; candidate : string
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* slice = Slice.gen ~pad_char:gen_any_byte ~body_char:gen_any_byte in
    let body = slice.body in
    let len = String.length body in
    let+ candidate =
      Gen.weighted_union
        [ 3.0, Gen.return body
        ; ( 4.0
          , if len = 0
            then Gen.map gen_any_byte ~f:String.of_char
            else
              let* idx = Gen.int_uniform_inclusive 0 (len - 1) in
              let+ mask =
                Gen.weighted_union
                  [ 2.0, Gen.of_list [ 1; 2; 0x80; 0xff ]
                  ; 2.0, Gen.int_uniform_inclusive 1 255
                  ]
              in
              let b = Stdlib.Bytes.of_string body in
              Stdlib.Bytes.set b idx (xor_char (String.get body idx) mask);
              Stdlib.Bytes.unsafe_to_string b )
        ; ( 2.0
          , let* extra = gen_any_byte in
            if len = 0
            then Gen.return (String.of_char extra)
            else
              Gen.of_list
                [ body ^ String.of_char extra
                ; String.of_char extra ^ body
                ; String.prefix body (len - 1)
                ; String.drop_prefix body 1
                ] )
        ; 1.0, gen_string_with_len gen_slice_len gen_any_byte
        ]
    in
    { slice; candidate }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { slice; candidate } ->
      Sequence.append
        (Sequence.map (Shrink.shrink Slice.shrink slice) ~f:(fun slice ->
           { slice; candidate }))
        (Sequence.map
           (Shrink.shrink quickcheck_shrinker_string candidate)
           ~f:(fun candidate -> { slice; candidate })))
  ;;
end

let%quick_test ("equal_string_unchecked matches reference" [@config quick_test_config]) =
  fun ({ slice; candidate } : Equal_case.t) ->
  let bytes, pos, len = Slice.to_bytes_range slice in
  let actual = SBytes.equal_string_unchecked bytes ~pos ~len candidate in
  let expected = String.equal slice.body candidate in
  assert (Bool.equal actual expected)
;;

module Generic_slice = struct
  type t = Slice.t [@@deriving sexp_of]

  let quickcheck_generator = Slice.gen ~pad_char:gen_any_byte ~body_char:gen_any_byte
  let quickcheck_shrinker = Slice.shrink
end

let%quick_test
    ("sub_string_unchecked matches Bytes.sub_string" [@config quick_test_config])
  =
  fun (slice : Generic_slice.t) ->
  let bytes, pos, len = Slice.to_bytes_range slice in
  let actual = SBytes.sub_string_unchecked bytes ~pos ~len in
  assert (String.equal actual slice.body);
  if len > 0
  then (
    Stdlib.Bytes.set bytes pos (xor_char (Stdlib.Bytes.get bytes pos) 0xff);
    assert (String.equal actual slice.body))
;;

module Trim_slice = struct
  type t = Slice.t [@@deriving sexp_of]

  let gen_trim_char =
    Gen.weighted_union
      [ 5.0, Gen.of_list [ ' '; '\t'; '\r'; '\n' ]
      ; 3.0, Gen.of_list [ '\011'; '\012'; '\000'; '\127'; '\128'; '\160'; '\255' ]
      ; 3.0, Gen.char_print
      ; 1.0, Gen.char_uniform_inclusive '\000' '\255'
      ]
  ;;

  let quickcheck_generator = Slice.gen ~pad_char:gen_trim_char ~body_char:gen_trim_char
  let quickcheck_shrinker = Slice.shrink
end

let is_ascii_ws = function
  | ' ' | '\t' | '\r' | '\n' -> true
  | _ -> false
;;

let ref_trim s =
  let len = String.length s in
  let l = ref 0 in
  let r = ref (len - 1) in
  while !l <= !r && is_ascii_ws (String.get s !l) do
    Int.incr l
  done;
  while !r >= !l && is_ascii_ws (String.get s !r) do
    Int.decr r
  done;
  if !l > !r then "" else String.sub s ~pos:!l ~len:(!r - !l + 1)
;;

let%quick_test ("trim_sub_string_unchecked matches reference" [@config quick_test_config])
  =
  fun (slice : Trim_slice.t) ->
  let bytes, pos, len = Slice.to_bytes_range slice in
  let actual = SBytes.trim_sub_string_unchecked bytes ~pos ~len in
  let expected = ref_trim slice.body in
  assert (String.equal actual expected);
  if len > 0
  then (
    Stdlib.Bytes.set bytes pos (xor_char (Stdlib.Bytes.get bytes pos) 0xff);
    assert (String.equal actual expected))
;;

module Keyword_case = struct
  type t =
    { keywords : string list
    ; probes : Slice.t list
    }
  [@@deriving sexp_of]

  let gen_keyword =
    Gen.weighted_union
      [ 1.0, Gen.return ""
      ; 2.0, gen_string_with_len (Gen.int_uniform_inclusive 1 4) gen_any_byte
      ; 4.0, gen_string_with_len (Gen.int_uniform_inclusive 5 24) gen_any_byte
      ; ( 2.0
        , (* Deliberate hash_slice collision family: len = 11 with fixed bytes
             at indices 0, 2 (len/4), 5 (len/2), and 10 (len-1), differing at
             indices 1 and 6. *)
          let* a = gen_any_byte in
          let+ b = gen_any_byte in
          Printf.sprintf "a%cdefg%chijz" a b )
      ]
  ;;

  let quickcheck_generator =
    let* n =
      Gen.weighted_union
        [ 1.0, Gen.return 0
        ; 3.0, Gen.int_uniform_inclusive 1 12
        ; 2.0, Gen.int_uniform_inclusive 13 48
        ]
    in
    let* keywords = Gen.list_with_length ~length:n gen_keyword in
    let wrap_slice body =
      let* prefix = gen_string_with_len gen_pad_len gen_any_byte in
      let+ suffix = gen_string_with_len gen_pad_len gen_any_byte in
      { Slice.prefix; body; suffix }
    in
    let gen_probe =
      match keywords with
      | [] -> Slice.gen ~pad_char:gen_any_byte ~body_char:gen_any_byte
      | _ ->
        Gen.weighted_union
          [ ( 3.0
            , let* kw = Gen.of_list keywords in
              wrap_slice kw )
          ; ( 3.0
            , let* kw = Gen.of_list keywords in
              let len = String.length kw in
              if len = 0
              then wrap_slice "x"
              else
                let* idx = Gen.int_uniform_inclusive 0 (len - 1) in
                let b = Stdlib.Bytes.of_string kw in
                Stdlib.Bytes.set b idx (xor_char (String.get kw idx) 1);
                wrap_slice (Stdlib.Bytes.unsafe_to_string b) )
          ; 2.0, Slice.gen ~pad_char:gen_any_byte ~body_char:gen_any_byte
          ]
    in
    let+ probes = Gen.list_with_length ~length:10 gen_probe in
    { keywords; probes }
  ;;

  let quickcheck_shrinker = Shrink.atomic
end

let ref_find_keyword keywords s =
  match Array.findi keywords ~f:(fun _ kw -> String.equal kw s) with
  | Some (i, _) -> i
  | None -> -1
;;

let%quick_test
    ("Keyword_table.find_unchecked matches linear search" [@config keyword_test_config])
  =
  fun ({ keywords; probes } : Keyword_case.t) ->
  let keywords = Array.of_list keywords in
  let tbl = SBytes.Keyword_table.create keywords in
  Array.iter keywords ~f:(fun kw ->
    let padded = Stdlib.Bytes.of_string ("__!" ^ kw ^ "!__") in
    let actual =
      SBytes.Keyword_table.find_unchecked tbl padded ~pos:3 ~len:(String.length kw)
    in
    let expected = ref_find_keyword keywords kw in
    assert (Int.equal actual expected));
  List.iter probes ~f:(fun slice ->
    let bytes, pos, len = Slice.to_bytes_range slice in
    let actual = SBytes.Keyword_table.find_unchecked tbl bytes ~pos ~len in
    let expected = ref_find_keyword keywords slice.body in
    assert (Int.equal actual expected))
;;

let%quick_test
    ("String.index_from_unchecked and rindex_from_unchecked" [@config quick_test_config])
  =
  fun ({ slice; target } : Single_char_case.t) ->
  let s = slice.body in
  let len = String.length s in
  let pos_fwd = if len = 0 then 0 else String.length slice.prefix % (len + 1) in
  let actual_fwd = SString.index_from_unchecked s pos_fwd target in
  let expected_fwd =
    match Stdlib.String.index_from_opt s pos_fwd target with
    | None -> -1
    | Some i -> i
  in
  assert (Int.equal actual_fwd expected_fwd);
  let pos_rev = if len = 0 then -1 else (String.length slice.suffix % (len + 1)) - 1 in
  let actual_rev = SString.rindex_from_unchecked s pos_rev target in
  let expected_rev =
    match Stdlib.String.rindex_from_opt s pos_rev target with
    | None -> -1
    | Some i -> i
  in
  assert (Int.equal actual_rev expected_rev)
;;

module Affix_case = struct
  type t =
    { s : string
    ; affix : string
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* s = gen_string_with_len gen_slice_len gen_any_byte in
    let len = String.length s in
    let+ affix =
      Gen.weighted_union
        [ ( 3.0
          , let+ k = Gen.int_uniform_inclusive 0 len in
            String.prefix s k )
        ; ( 3.0
          , let+ k = Gen.int_uniform_inclusive 0 len in
            String.suffix s k )
        ; ( 3.0
          , let* k = Gen.int_uniform_inclusive 1 (Int.max 1 len) in
            let base =
              if k <= len then String.prefix s k else s ^ String.make (k - len) 'x'
            in
            let+ idx = Gen.int_uniform_inclusive 0 (String.length base - 1) in
            let b = Stdlib.Bytes.of_string base in
            Stdlib.Bytes.set b idx (xor_char (String.get base idx) 1);
            Stdlib.Bytes.unsafe_to_string b )
        ; 2.0, gen_string_with_len gen_slice_len gen_any_byte
        ]
    in
    { s; affix }
  ;;

  let quickcheck_shrinker = Shrink.atomic
end

let%quick_test
    ("String.starts_with and ends_with match Stdlib" [@config quick_test_config])
  =
  fun ({ s; affix } : Affix_case.t) ->
  assert (
    Bool.equal
      (SString.starts_with ~prefix:affix s)
      (Stdlib.String.starts_with ~prefix:affix s));
  assert (
    Bool.equal
      (SString.ends_with ~suffix:affix s)
      (Stdlib.String.ends_with ~suffix:affix s))
;;

let ref_escape_only c s =
  let buf = Buffer.create (String.length s) in
  String.iter s ~f:(fun ch ->
    if Char.equal ch c then Buffer.add_char buf '\\';
    Buffer.add_char buf ch);
  Buffer.contents buf
;;

let%quick_test ("String.escape_only matches reference" [@config quick_test_config]) =
  fun ({ slice; target } : Single_char_case.t) ->
  let actual = SString.escape_only target slice.body in
  let expected = ref_escape_only target slice.body in
  assert (String.equal actual expected)
;;

module Sexp_escape_string = struct
  type t = string [@@deriving sexp_of]

  let gen_utf8_chunk =
    Gen.weighted_union
      [ 4.0, Gen.map Gen.char_print ~f:String.of_char
      ; ( 4.0
        , Gen.of_list
            [ "\""
            ; "\\"
            ; "%"
            ; "%{"
            ; "%%{"
            ; "("
            ; ")"
            ; ";"
            ; " "
            ; "\t"
            ; "\n"
            ; "\r"
            ; "\b"
            ; "\000"
            ; "\031"
            ; "\032"
            ; "\127"
            ; "\128"
            ; "\255"
            ; "\xc3\xa9"
            ; "\xe2\x82\xac"
            ; "\xf0\x9f\x98\x80"
            ; "\xc3"
            ; "\xe2\x82"
            ] )
      ; 2.0, Gen.map gen_any_byte ~f:String.of_char
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 24 in
    Gen.list_with_length ~length:n gen_utf8_chunk |> Gen.map ~f:String.concat
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let ref_escape0_quote_if_needed s =
  let len = String.length s in
  if len = 0
  then "\"\""
  else (
    let needs_quoting = ref false in
    let buf = Buffer.create (len + 2) in
    Buffer.add_char buf '"';
    for i = 0 to len - 1 do
      match String.get s i with
      | ('\"' | '\\') as c ->
        needs_quoting := true;
        Buffer.add_char buf '\\';
        Buffer.add_char buf c
      | '\n' ->
        needs_quoting := true;
        Buffer.add_string buf "\\n"
      | '\t' ->
        needs_quoting := true;
        Buffer.add_string buf "\\t"
      | '\r' ->
        needs_quoting := true;
        Buffer.add_string buf "\\r"
      | '\b' ->
        needs_quoting := true;
        Buffer.add_string buf "\\b"
      | ' ' ->
        needs_quoting := true;
        Buffer.add_char buf ' '
      | '!' .. '~' as c -> Buffer.add_char buf c
      | c ->
        needs_quoting := true;
        let a = Char.to_int c in
        Buffer.add_char buf '\\';
        Buffer.add_char buf (Char.of_int_exn (48 + (a / 100)));
        Buffer.add_char buf (Char.of_int_exn (48 + (a / 10 % 10)));
        Buffer.add_char buf (Char.of_int_exn (48 + (a % 10)))
    done;
    Buffer.add_char buf '"';
    if !needs_quoting then Buffer.contents buf else s)
;;

let ref_atom_is_valid s =
  let len = String.length s in
  let rec loop i =
    i = len
    ||
    match String.get s i with
    | '%' -> after_percent (i + 1)
    | '"' | '(' | ')' | ';' | '\000' .. '\032' | '\127' .. '\255' -> false
    | _ -> loop (i + 1)
  and after_percent i =
    i = len
    ||
    match String.get s i with
    | '%' -> after_percent (i + 1)
    | '"' | '(' | ')' | ';' | '\000' .. '\032' | '\127' .. '\255' | '{' -> false
    | _ -> loop (i + 1)
  in
  len > 0 && loop 0
;;

let ref_dune_sexp_quoted s =
  let len = String.length s in
  let buf = Buffer.create (len + 2) in
  Buffer.add_char buf '"';
  let i = ref 0 in
  while !i < len do
    (match String.get s !i with
     | ('\"' | '\\') as c ->
       Buffer.add_char buf '\\';
       Buffer.add_char buf c
     | '\n' -> Buffer.add_string buf "\\n"
     | '\t' -> Buffer.add_string buf "\\t"
     | '\r' -> Buffer.add_string buf "\\r"
     | '\b' -> Buffer.add_string buf "\\b"
     | '%' when !i + 1 < len && Char.equal (String.get s (!i + 1)) '{' ->
       Buffer.add_string buf "\\%"
     | ' ' .. '~' as c -> Buffer.add_char buf c
     | c ->
       let a = Char.to_int c in
       let decode = Stdlib.String.get_utf_8_uchar s !i in
       let uchar_len = Stdlib.Uchar.utf_decode_length decode in
       if a >= 128 && Stdlib.Uchar.utf_decode_is_valid decode && uchar_len > 1
       then (
         Buffer.add_substring buf s ~pos:!i ~len:uchar_len;
         i := !i + uchar_len - 1)
       else (
         Buffer.add_char buf '\\';
         Buffer.add_char buf (Char.of_int_exn (48 + (a / 100)));
         Buffer.add_char buf (Char.of_int_exn (48 + (a / 10 % 10)));
         Buffer.add_char buf (Char.of_int_exn (48 + (a % 10)))));
    Int.incr i
  done;
  Buffer.add_char buf '"';
  Buffer.contents buf
;;

let%quick_test
    ("Escape0, Dune_sexp.Atom, and Dune_sexp.Escape match reference"
     [@config quick_test_config])
  =
  fun (s : Sexp_escape_string.t) ->
  assert (String.equal (Stdune.Escape0.quote_if_needed s) (ref_escape0_quote_if_needed s));
  assert (Bool.equal (Stdune.Dune_sexp.Atom.is_valid s) (ref_atom_is_valid s));
  assert (
    String.equal (Stdune.Dune_sexp.to_string (Quoted_string s)) (ref_dune_sexp_quoted s))
;;
