open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module SString = Stdune.String

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 4_000
  ; sizes = Sequence.cycle_list_exn (List.init 24 ~f:Fn.id)
  }
;;

let gen_char_rich =
  Gen.weighted_union
    [ ( 4.0
      , Gen.of_list
          [ 'a'; 'A'; 'z'; 'Z'; '@'; '['; '`'; '{'; '_'; ','; ' '; '\t'; '\r'; '\n'; '/' ]
      )
    ; 3.0, Gen.char_print
    ; 2.0, Gen.char_uniform_inclusive '\000' '\255'
    ]
;;

let gen_rich_string =
  let* len =
    Gen.weighted_union
      [ 5.0, Gen.int_uniform_inclusive 0 24; 2.0, Gen.int_uniform_inclusive 25 80 ]
  in
  Gen.list_with_length ~length:len gen_char_rich |> Gen.map ~f:String.of_char_list
;;

module Affix_case = struct
  type t =
    { s : string
    ; prefix : string
    ; suffix : string
    }
  [@@deriving sexp_of]

  let randomize_case s =
    let+ flips = Gen.list_with_length ~length:(String.length s) Gen.bool in
    String.mapi s ~f:(fun i c ->
      if List.nth_exn flips i
      then if Char.is_lowercase c then Char.uppercase c else Char.lowercase c
      else c)
  ;;

  let quickcheck_generator =
    let* s = gen_rich_string in
    let len = String.length s in
    let* prefix =
      Gen.weighted_union
        [ ( 4.0
          , let* k = Gen.int_uniform_inclusive 0 len in
            randomize_case (String.prefix s k) )
        ; 2.0, gen_rich_string
        ]
    in
    let+ suffix =
      Gen.weighted_union
        [ ( 4.0
          , let* k = Gen.int_uniform_inclusive 0 len in
            randomize_case (String.suffix s k) )
        ; 2.0, gen_rich_string
        ]
    in
    { s; prefix; suffix }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { s; prefix; suffix } ->
      Sequence.concat
        (Sequence.of_list
           [ Sequence.map (Shrink.shrink quickcheck_shrinker_string s) ~f:(fun s ->
               { s; prefix; suffix })
           ; Sequence.map
               (Shrink.shrink quickcheck_shrinker_string prefix)
               ~f:(fun prefix -> { s; prefix; suffix })
           ; Sequence.map
               (Shrink.shrink quickcheck_shrinker_string suffix)
               ~f:(fun suffix -> { s; prefix; suffix })
           ]))
  ;;
end

let%quick_test
    ("String.Caseless and drop_prefix_and_suffix match reference"
     [@config quick_test_config])
  =
  fun ({ s; prefix; suffix } : Affix_case.t) ->
  let ls = String.lowercase s in
  let lp = String.lowercase prefix in
  let lsu = String.lowercase suffix in
  let exp_dp =
    if String.is_prefix ls ~prefix:lp
    then Some (String.drop_prefix s (String.length prefix))
    else None
  in
  let exp_ds =
    if String.is_suffix ls ~suffix:lsu
    then Some (String.drop_suffix s (String.length suffix))
    else None
  in
  assert (Option.equal String.equal (SString.Caseless.drop_prefix ~prefix s) exp_dp);
  assert (Option.equal String.equal (SString.Caseless.drop_suffix ~suffix s) exp_ds);
  assert (
    String.equal
      (SString.Caseless.drop_prefix_if_exists s ~prefix)
      (Option.value exp_dp ~default:s));
  assert (
    String.equal
      (SString.Caseless.drop_suffix_if_exists s ~suffix)
      (Option.value exp_ds ~default:s));
  let dps = SString.drop_prefix_and_suffix s ~prefix ~suffix in
  match dps with
  | Some mid -> assert (String.equal (prefix ^ mid ^ suffix) s)
  | None ->
    assert (
      not
        (String.length s >= String.length prefix + String.length suffix
         && String.is_prefix s ~prefix
         && String.is_suffix s ~suffix))
;;

module String_list_case = struct
  type t = string list [@@deriving sexp_of]

  let quickcheck_generator =
    Gen.weighted_union
      [ ( 3.0
        , let* pfx =
            let* n = Gen.int_uniform_inclusive 0 6 in
            Gen.list_with_length ~length:n gen_char_rich |> Gen.map ~f:String.of_char_list
          in
          let* count = Gen.int_uniform_inclusive 0 8 in
          Gen.list_with_length
            ~length:count
            (let+ tail = gen_rich_string in
             pfx ^ tail) )
      ; ( 2.0
        , let* count = Gen.int_uniform_inclusive 0 8 in
          Gen.list_with_length ~length:count gen_rich_string )
      ]
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_list quickcheck_shrinker_string
end

let%quick_test ("String.longest_prefix is maximal" [@config quick_test_config]) =
  fun (xs : String_list_case.t) ->
  let lp = SString.longest_prefix xs in
  match xs with
  | [] -> assert (String.is_empty lp)
  | first :: _ ->
    List.iter xs ~f:(fun s -> assert (String.is_prefix s ~prefix:lp));
    let lplen = String.length lp in
    if List.for_all xs ~f:(fun s -> String.length s > lplen)
    then (
      let next = String.get first lplen in
      assert (not (List.for_all xs ~f:(fun s -> Char.equal (String.get s lplen) next))))
;;
