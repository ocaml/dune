open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module SPath = Stdune.Path
module SFilename = Stdune.Filename

let () = Dune_tests_common.init ()
let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 24 ~f:Fn.id)
  }
;;

let gen_valid_comp_char =
  Gen.weighted_union
    [ 4.0, Gen.of_list [ 'a'; 'b'; 'c'; '.'; '_'; '-'; '0'; '1' ]
    ; 2.0, Gen.char_alphanum
    ]
;;

let gen_valid_comp =
  let gen_random =
    let* len = Gen.int_uniform_inclusive 1 6 in
    let+ cs = Gen.list_with_length ~length:len gen_valid_comp_char in
    let s = String.of_char_list cs in
    if String.equal s "." || String.equal s ".." then "x" ^ s else s
  in
  Gen.weighted_union
    [ ( 4.0
      , Gen.of_list [ "a"; "b"; "ab"; "ba"; "foo"; "bar"; ".hidden"; "a.ml"; "a."; "..." ]
      )
    ; 3.0, gen_random
    ]
;;

let gen_comps_len =
  Gen.weighted_union
    [ 2.0, Gen.return 0
    ; 5.0, Gen.int_uniform_inclusive 1 6
    ; 2.0, Gen.int_uniform_inclusive 7 25
    ]
;;

module Local_comps = struct
  type t = string list [@@deriving sexp_of]

  let quickcheck_generator =
    let* n = gen_comps_len in
    Gen.list_with_length ~length:n gen_valid_comp
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_list Shrink.atomic
end

module Raw_rel_path = struct
  type t = string [@@deriving sexp_of]

  let gen_token =
    Gen.weighted_union
      [ 4.0, gen_valid_comp; 2.0, Gen.of_list [ ""; "."; ".."; "..."; ".a"; "a." ] ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 10 in
    let* tokens = Gen.list_with_length ~length:n gen_token in
    let+ sep_prefix = Gen.of_list [ ""; "./"; ".//"; "" ] in
    let s = sep_prefix ^ String.concat ~sep:"/" tokens in
    if String.is_prefix s ~prefix:"/" then "a" ^ s else s
  ;;

  let quickcheck_shrinker =
    Shrink.filter quickcheck_shrinker_string ~f:(fun s ->
      not (String.is_prefix s ~prefix:"/"))
  ;;
end

let ref_canonicalize_rel ~base s =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | ("" | ".") :: rest -> loop acc rest
    | ".." :: rest ->
      (match acc with
       | [] -> Error `Outside_the_workspace
       | _ :: tl -> loop tl rest)
    | comp :: rest -> loop (comp :: acc) rest
  in
  loop (List.rev base) (String.split s ~on:'/')
;;

let local_of_comps comps =
  SPath.Local.of_comps (List.map comps ~f:SFilename.of_string_exn)
;;

let%quick_test
    ("Path.Local parsing, explode, parent, basename, split_first"
     [@config quick_test_config])
  =
  fun (base_comps : Local_comps.t) (raw : Raw_rel_path.t) ->
  if not Stdlib.Sys.win32
  then (
    let expected = ref_canonicalize_rel ~base:[] raw in
    (match SPath.Local.parse_string_result raw, expected with
     | Error `Outside_the_workspace, Error `Outside_the_workspace -> ()
     | Ok p, Ok comps ->
       let expected_str =
         match comps with
         | [] -> "."
         | _ -> String.concat ~sep:"/" comps
       in
       assert (String.equal (SPath.Local.to_string p) expected_str);
       assert (Bool.equal (SPath.Local.is_root p) (List.is_empty comps));
       let exploded = SPath.Local.explode p |> List.map ~f:SFilename.to_string in
       assert (List.equal String.equal exploded comps);
       assert (SPath.Local.equal (local_of_comps comps) p);
       (match List.rev comps with
        | [] ->
          assert (Option.is_none (SPath.Local.parent p));
          assert (Option.is_none (SPath.Local.basename_opt p));
          assert (Option.is_none (SPath.Local.split_first_component p))
        | last :: rev_init ->
          let init = List.rev rev_init in
          assert (
            Option.equal
              SPath.Local.equal
              (SPath.Local.parent p)
              (Some (local_of_comps init)));
          assert (String.equal (SFilename.to_string (SPath.Local.basename p)) last);
          assert (
            SPath.Local.equal
              (SPath.Local.relative_fname
                 (local_of_comps init)
                 (SFilename.of_string_exn last))
              p));
       (match comps with
        | [] -> ()
        | hd :: tl ->
          (match SPath.Local.split_first_component p with
           | None -> assert false
           | Some (first, rest) ->
             assert (String.equal (SFilename.to_string first) hd);
             assert (SPath.Local.equal rest (local_of_comps tl))))
     | _ -> assert false);
    (* Path.Local.relative from a non-root base *)
    let base = local_of_comps base_comps in
    let actual =
      try Ok (SPath.Local.relative base raw) with
      | Stdune.User_error.E _ -> Error `Outside_the_workspace
    in
    match actual, ref_canonicalize_rel ~base:base_comps raw with
    | Error `Outside_the_workspace, Error `Outside_the_workspace -> ()
    | Ok p, Ok comps -> assert (SPath.Local.equal p (local_of_comps comps))
    | _ -> assert false)
;;

let ref_reach ~from ~to_ =
  let rec drop_common a b =
    match a, b with
    | x :: xs, y :: ys when String.equal x y -> drop_common xs ys
    | _ -> a, b
  in
  let rem_from, rem_to = drop_common from to_ in
  let ups = List.init (List.length rem_from) ~f:(fun _ -> "..") in
  match ups @ rem_to with
  | [] -> "."
  | parts -> String.concat ~sep:"/" parts
;;

let%quick_test
    ("Path.Local.reach matches component reference and round-trips"
     [@config quick_test_config])
  =
  fun (shared : Local_comps.t) (tail_from : Local_comps.t) (tail_to : Local_comps.t) ->
  let from_comps = shared @ tail_from in
  let to_comps = shared @ tail_to in
  let from = local_of_comps from_comps in
  let to_ = local_of_comps to_comps in
  let actual = SPath.Local.reach to_ ~from in
  let expected = ref_reach ~from:from_comps ~to_:to_comps in
  assert (String.equal actual expected);
  assert (SPath.Local.equal (SPath.Local.relative from actual) to_)
;;

let%quick_test ("Path.Local descendant and append" [@config quick_test_config]) =
  fun (a_comps : Local_comps.t) (b_comps : Local_comps.t) ->
  let a = local_of_comps a_comps in
  let b = local_of_comps b_comps in
  let ab = SPath.Local.append a b in
  assert (SPath.Local.equal ab (local_of_comps (a_comps @ b_comps)));
  assert (SPath.Local.is_descendant ab ~of_:a);
  assert (Option.equal SPath.Local.equal (SPath.Local.descendant ab ~of_:a) (Some b));
  if not (List.is_empty a_comps)
  then (
    let sibling = SPath.Local.extend_basename a ~suffix:(SFilename.of_string_exn "x") in
    assert (not (SPath.Local.is_descendant sibling ~of_:a));
    assert (Option.is_none (SPath.Local.descendant sibling ~of_:a)));
  assert (
    Bool.equal
      (SPath.Local.is_descendant a ~of_:b)
      (Option.is_some (SPath.Local.descendant a ~of_:b)));
  match SPath.Local.descendant a ~of_:b with
  | None -> ()
  | Some rel -> assert (SPath.Local.equal (SPath.Local.append b rel) a)
;;

let%quick_test
    ("Path.External.is_descendant and Path.drop_prefix" [@config quick_test_config])
  =
  fun (a_comps : Local_comps.t)
    (b_comps : Local_comps.t)
    (trailing_a : bool)
    (trailing_b : bool) ->
  if not Stdlib.Sys.win32
  then (
    let ext_of_comps comps ~trailing =
      let base = "/" ^ String.concat ~sep:"/" comps in
      let s = if trailing && not (String.equal base "/") then base ^ "/" else base in
      SPath.External.of_string s
    in
    let ea = ext_of_comps a_comps ~trailing:trailing_a in
    let eab = ext_of_comps (a_comps @ b_comps) ~trailing:trailing_b in
    assert (SPath.External.is_descendant ea ~of_:ea);
    assert (SPath.External.is_descendant eab ~of_:ea);
    assert (SPath.External.is_descendant eab ~of_:SPath.External.root);
    if not (List.is_empty a_comps)
    then (
      let sibling =
        SPath.External.of_string ("/" ^ String.concat ~sep:"/" a_comps ^ "x")
      in
      assert (not (SPath.External.is_descendant sibling ~of_:ea));
      if not (List.is_empty b_comps)
      then assert (not (SPath.External.is_descendant ea ~of_:eab)));
    (* Path.drop_prefix positive and negative cases *)
    let src_a = SPath.source (SPath.Source.of_local (local_of_comps a_comps)) in
    let src_ab =
      SPath.source (SPath.Source.of_local (local_of_comps (a_comps @ b_comps)))
    in
    assert (
      Option.equal
        SPath.Local.equal
        (SPath.drop_prefix src_ab ~prefix:src_a)
        (Some (local_of_comps b_comps)));
    assert (
      Option.equal
        SPath.Local.equal
        (SPath.drop_prefix src_ab ~prefix:SPath.root)
        (Some (local_of_comps (a_comps @ b_comps))));
    assert (Option.is_none (SPath.drop_prefix (SPath.external_ eab) ~prefix:SPath.root));
    assert (Option.is_none (SPath.drop_prefix src_ab ~prefix:(SPath.external_ ea)));
    if not (List.is_empty b_comps)
    then assert (Option.is_none (SPath.drop_prefix src_a ~prefix:src_ab));
    if not (List.is_empty a_comps)
    then (
      let sibling_src =
        SPath.source
          (SPath.Source.of_local
             (SPath.Local.extend_basename
                (local_of_comps a_comps)
                ~suffix:(SFilename.of_string_exn "x")))
      in
      assert (Option.is_none (SPath.drop_prefix sibling_src ~prefix:src_a)));
    let bld = SPath.build (SPath.Build.of_local (local_of_comps (a_comps @ b_comps))) in
    assert (Option.is_some (SPath.drop_prefix bld ~prefix:SPath.root));
    if not (trailing_b && List.is_empty b_comps && not trailing_a)
    then
      if not (trailing_a && List.is_empty b_comps && not trailing_b)
      then
        assert (
          Option.equal
            SPath.Local.equal
            (SPath.drop_prefix (SPath.external_ eab) ~prefix:(SPath.external_ ea))
            (Some (local_of_comps b_comps))))
;;

module Ext_case = struct
  type t =
    { comps : string list
    ; kind : [ `Source | `Build | `External ]
    ; new_ext : string
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 1 5 in
    let* comps = Gen.list_with_length ~length:n gen_valid_comp in
    let* kind = Gen.of_list [ `Source; `Build; `External ] in
    let+ new_ext = Gen.of_list [ ""; ".ml"; ".mli"; ".cmo"; ".tar.gz"; "." ] in
    { comps; kind; new_ext }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { comps; kind; new_ext } ->
      Sequence.map
        (Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) comps)
        ~f:(fun comps -> { comps; kind; new_ext })
      |> Sequence.filter ~f:(fun { comps; _ } -> not (List.is_empty comps)))
  ;;
end

let%quick_test ("Path extension operations" [@config quick_test_config]) =
  fun ({ comps; kind; new_ext } : Ext_case.t) ->
  if not Stdlib.Sys.win32
  then (
    let local = local_of_comps comps in
    let path =
      match kind with
      | `Source -> SPath.source (SPath.Source.of_local local)
      | `Build -> SPath.build (SPath.Build.of_local local)
      | `External ->
        SPath.external_ (SPath.External.of_string ("/" ^ SPath.Local.to_string local))
    in
    let base, ext = SPath.split_extension path in
    let ext_s = SFilename.Extension.Or_empty.to_string ext in
    assert (String.equal ext_s (Stdlib.Filename.extension (SPath.to_string path)));
    assert (String.equal (SPath.to_string base ^ ext_s) (SPath.to_string path));
    let mapped =
      SPath.map_extension path ~f:(fun _ ->
        SFilename.Extension.Or_empty.of_string_exn new_ext)
    in
    assert (String.equal (SPath.to_string mapped) (SPath.to_string base ^ new_ext));
    if not (String.is_empty new_ext)
    then (
      let set =
        SPath.set_extension path ~ext:(SFilename.Extension.of_string_exn new_ext)
      in
      assert (SPath.equal set mapped)))
;;
