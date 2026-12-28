open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module GI = Gitignore

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 1_500
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

let gen_seg =
  Gen.weighted_union
    [ ( 4.0
      , Gen.of_list
          [ "a"
          ; "b"
          ; "c"
          ; "foo"
          ; "bar"
          ; "a.ml"
          ; "b.ml"
          ; ".env"
          ; "a+b"
          ; "a(b)"
          ; "$x"
          ; "a^b"
          ; "a{b}"
          ; "#hash"
          ; "!bang"
          ; "sp "
          ] )
    ; ( 3.0
      , Gen.of_list
          [ "*"
          ; "*.ml"
          ; "a*"
          ; "?"
          ; "??"
          ; "[ab]"
          ; "[a-c]"
          ; "[!a-c]"
          ; "[^a]"
          ; "foo*"
          ; "***"
          ; "a**b"
          ; "\\*"
          ; "\\?"
          ; "\\[a\\]"
          ; "\\#hash"
          ; "\\!bang"
          ; "sp\\ "
          ] )
    ; 2.0, Gen.return "**"
    ]
;;

let gen_rule_line =
  Gen.weighted_union
    [ 1.0, Gen.of_list [ ""; "   "; "# comment"; "\\#hash"; "\\!bang" ]
    ; ( 6.0
      , let* negated =
          Gen.weighted_union [ 2.0, Gen.return true; 3.0, Gen.return false ]
        in
        let* anchored = Gen.bool in
        let* dir_only = Gen.bool in
        let* sep = Gen.weighted_union [ 5.0, Gen.return "/"; 1.0, Gen.return "//" ] in
        let* trailing_ws =
          Gen.weighted_union
            [ 5.0, Gen.return ""; 1.0, Gen.return "  "; 1.0, Gen.return "\\ " ]
        in
        let* n_segs = Gen.int_uniform_inclusive 1 3 in
        let+ segs = Gen.list_with_length ~length:n_segs gen_seg in
        let prefix = (if negated then "!" else "") ^ if anchored then "/" else "" in
        let suffix = (if dir_only then "/" else "") ^ trailing_ws in
        prefix ^ String.concat ~sep segs ^ suffix )
    ]
;;

let gen_path_comps =
  let comp =
    Gen.of_list
      [ "a"
      ; "b"
      ; "c"
      ; "foo"
      ; "bar"
      ; "a.ml"
      ; "b.ml"
      ; ".env"
      ; "a+b"
      ; "a(b)"
      ; "$x"
      ; "a^b"
      ; "a{b}"
      ; "#hash"
      ; "!bang"
      ; "sp "
      ]
  in
  let* n = Gen.int_uniform_inclusive 1 4 in
  Gen.list_with_length ~length:n comp
;;

module Gitignore_case = struct
  type t =
    { lines : string list
    ; crlf : bool
    ; path : string
    ; is_dir : bool
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 10 in
    let* lines = Gen.list_with_length ~length:n gen_rule_line in
    let* crlf = Gen.bool in
    let* comps = gen_path_comps in
    let+ is_dir = Gen.bool in
    { lines; crlf; path = String.concat ~sep:"/" comps; is_dir }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { lines; crlf; path; is_dir } ->
      let by_lines =
        Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) lines
        |> Sequence.map ~f:(fun l -> { lines = l; crlf; path; is_dir })
      in
      let by_crlf =
        if crlf
        then Sequence.singleton { lines; crlf = false; path; is_dir }
        else Sequence.empty
      in
      Sequence.append by_lines by_crlf)
  ;;
end

let ref_match_entry lines ~path ~is_dir =
  List.fold_right lines ~init:GI.Status.Unmatched ~f:(fun line acc ->
    match acc with
    | GI.Status.Ignored | Unignored -> acc
    | Unmatched ->
      let single = GI.parse line in
      GI.match_entry single ~path ~is_dir)
;;

let ref_is_ignored lines ~path ~is_dir =
  let comps = String.split path ~on:'/' in
  let rec loop prefix = function
    | [] -> false
    | [ last ] ->
      let full = if String.is_empty prefix then last else prefix ^ "/" ^ last in
      GI.Status.equal (ref_match_entry lines ~path:full ~is_dir) Ignored
    | dir :: rest ->
      let full = if String.is_empty prefix then dir else prefix ^ "/" ^ dir in
      (match ref_match_entry lines ~path:full ~is_dir:true with
       | Ignored -> true
       | Unignored | Unmatched -> loop full rest)
  in
  loop "" comps
;;

let%quick_test
    ("Gitignore compiled matcher agrees with rule-by-rule evaluation"
     [@config quick_test_config])
  =
  fun ({ lines; crlf; path; is_dir } : Gitignore_case.t) ->
  let sep = if crlf then "\r\n" else "\n" in
  let compiled = GI.parse (String.concat ~sep lines) in
  let actual_status = GI.match_entry compiled ~path ~is_dir in
  let expected_status = ref_match_entry lines ~path ~is_dir in
  assert (GI.Status.equal actual_status expected_status);
  let actual_ignored = GI.is_ignored compiled ~path ~is_dir in
  let expected_ignored = ref_is_ignored lines ~path ~is_dir in
  assert (Bool.equal actual_ignored expected_ignored)
;;
