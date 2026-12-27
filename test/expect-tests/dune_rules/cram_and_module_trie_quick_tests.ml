open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module Cram_exec = Dune_rules.For_tests.Cram_exec
module Module_trie = Dune_rules.For_tests.Module_trie
module Module_name = Dune_lang.Module_name

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

module Noisy_cram = struct
  type t = string [@@deriving sexp_of]

  let gen_line =
    Gen.of_list
      [ "  $ echo hi"
      ; "  $ "
      ; "  > cont"
      ; "  >"
      ; "  >nospace"
      ; "  output"
      ; "  "
      ; " comment"
      ; " "
      ; "comment"
      ; ""
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 12 in
    let* lines = Gen.list_with_length ~length:n gen_line in
    let+ trailing_nl = Gen.bool in
    let body = String.concat ~sep:"\n" lines in
    if trailing_nl then body ^ "\n" else body
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let line_and_bol_at input offset =
  let lnum = ref 1 in
  let bol = ref 0 in
  for i = 0 to offset - 1 do
    if Char.equal input.[i] '\n'
    then (
      Int.incr lnum;
      bol := i + 1)
  done;
  !lnum, !bol
;;

let%quick_test
    ("Cram_lexer produces accurate monotonic locations, line/bol, and block contents"
     [@config quick_test_config])
  =
  fun (input : Noisy_cram.t) ->
  let lexbuf = Stdlib.Lexing.from_string input in
  let stanzas = Cram_exec.For_tests.cram_stanzas lexbuf in
  let len = String.length input in
  let prev_stop = ref 0 in
  List.iter stanzas ~f:(fun (loc, block) ->
    let start_pos = Stdune.Loc.start loc in
    let stop_pos = Stdune.Loc.stop loc in
    let start = start_pos.pos_cnum in
    let stop = stop_pos.pos_cnum in
    assert (start >= 0 && start <= len);
    assert (stop >= 0 && stop <= len);
    assert (start <= stop);
    assert (start >= !prev_stop);
    prev_stop := stop;
    let exp_start_lnum, exp_start_bol = line_and_bol_at input start in
    assert (Int.equal start_pos.pos_lnum exp_start_lnum);
    assert (Int.equal start_pos.pos_bol exp_start_bol);
    let exp_stop_lnum, exp_stop_bol = line_and_bol_at input stop in
    assert (Int.equal stop_pos.pos_lnum exp_stop_lnum);
    assert (Int.equal stop_pos.pos_bol exp_stop_bol);
    let slice = String.sub input ~pos:start ~len:(stop - start) in
    match block with
    | Command lines ->
      assert (not (List.is_empty lines));
      let reconstructed =
        List.mapi lines ~f:(fun i l ->
          if i = 0 then "$ " ^ l else if String.is_empty l then "  >" else "  > " ^ l)
        |> String.concat ~sep:"\n"
      in
      assert (String.equal slice reconstructed)
    | Comment lines ->
      assert (not (List.is_empty lines));
      let slice_lines = String.split slice ~on:'\n' in
      assert (String.equal (List.hd_exn slice_lines) (List.hd_exn lines));
      assert (String.equal (List.last_exn slice_lines) (List.last_exn lines));
      let rec is_subseq needle haystack =
        match needle, haystack with
        | [], _ -> true
        | _, [] -> false
        | x :: xs, y :: ys ->
          if String.equal x y then is_subseq xs ys else is_subseq needle ys
      in
      assert (is_subseq lines slice_lines))
;;

module Trie_ops = struct
  type path = string list [@@deriving sexp_of]

  type op =
    | Set of path * int
    | Remove of path
    | Filter_even
    | Set_map of path * (string * int) list
  [@@deriving sexp_of]

  type t =
    { ops1 : op list
    ; ops2 : op list
    ; queries : path list
    }
  [@@deriving sexp_of]

  let gen_seg = Gen.of_list [ "A"; "B"; "C"; "D" ]

  let gen_path =
    let* len = Gen.int_uniform_inclusive 1 3 in
    Gen.list_with_length ~length:len gen_seg
  ;;

  let gen_op =
    Gen.weighted_union
      [ ( 5.0
        , let* p = gen_path in
          let+ v = Gen.int_uniform_inclusive 0 20 in
          Set (p, v) )
      ; 3.0, Gen.map gen_path ~f:(fun p -> Remove p)
      ; 1.0, Gen.return Filter_even
      ; ( 1.5
        , let* p =
            let* len = Gen.int_uniform_inclusive 1 2 in
            Gen.list_with_length ~length:len gen_seg
          in
          let* k = Gen.int_uniform_inclusive 1 3 in
          let+ entries =
            Gen.list_with_length
              ~length:k
              (let* s = gen_seg in
               let+ v = Gen.int_uniform_inclusive 0 20 in
               s, v)
          in
          Set_map (p, entries) )
      ]
  ;;

  let quickcheck_generator =
    let* n1 = Gen.int_uniform_inclusive 0 12 in
    let* n2 = Gen.int_uniform_inclusive 0 10 in
    let* ops1 = Gen.list_with_length ~length:n1 gen_op in
    let* ops2 = Gen.list_with_length ~length:n2 gen_op in
    let+ queries = Gen.list_with_length ~length:8 gen_path in
    { ops1; ops2; queries }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { ops1; ops2; queries } ->
      let by_ops1 =
        Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) ops1
        |> Sequence.map ~f:(fun o -> { ops1 = o; ops2; queries })
      in
      let by_ops2 =
        Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) ops2
        |> Sequence.map ~f:(fun o -> { ops1; ops2 = o; queries })
      in
      Sequence.append by_ops1 by_ops2)
  ;;
end

let to_key (path : string list) : Module_name.t Stdune.Nonempty_list.t =
  match List.map path ~f:Module_name.of_checked_string with
  | [] -> assert false
  | x :: xs -> x :: xs
;;

let of_key (key : Module_name.t Stdune.Nonempty_list.t) : string list =
  Stdune.Nonempty_list.to_list key |> List.map ~f:Module_name.to_string
;;

module Path_key = struct
  type t = string list [@@deriving sexp_of]

  let compare = List.compare String.compare

  include Comparator.Make (struct
      type t = string list [@@deriving sexp_of]

      let compare = List.compare String.compare
    end)
end

let is_strict_prefix a b =
  let rec loop a b =
    match a, b with
    | [], _ :: _ -> true
    | x :: xs, y :: ys when String.equal x y -> loop xs ys
    | _ -> false
  in
  loop a b
;;

let model_set m path v =
  (* Module_trie.set keeps an existing strict-prefix leaf untouched, and
     overwrites any strict-descendant subtree when setting a prefix. *)
  if Map.existsi m ~f:(fun ~key ~data:_ -> is_strict_prefix key path)
  then m
  else (
    let m = Map.filter_keys m ~f:(fun k -> not (is_strict_prefix path k)) in
    Map.set m ~key:path ~data:v)
;;

let apply_ops ops =
  List.fold
    ops
    ~init:(Module_trie.empty, Map.empty (module Path_key))
    ~f:(fun (trie, model) op ->
      match op with
      | Trie_ops.Set (p, v) -> Module_trie.set trie (to_key p) v, model_set model p v
      | Remove p ->
        ( Module_trie.remove trie (to_key p)
        , Map.filter_keys model ~f:(fun k ->
            (not (List.equal String.equal k p)) && not (is_strict_prefix p k)) )
      | Filter_even ->
        ( Module_trie.filter_map trie ~f:(fun v -> if v % 2 = 0 then Some v else None)
        , Map.filter model ~f:(fun v -> v % 2 = 0) )
      | Set_map (p, entries) ->
        let dedup =
          List.fold entries ~init:Module_name.Map.empty ~f:(fun acc (s, v) ->
            Module_name.Map.set acc (Module_name.of_checked_string s) v)
        in
        let p_mods = List.map p ~f:Module_name.of_checked_string in
        let has_exact_or_desc =
          Map.existsi model ~f:(fun ~key ~data:_ ->
            List.equal String.equal key p || is_strict_prefix p key)
        in
        let has_strict_prefix =
          Map.existsi model ~f:(fun ~key ~data:_ -> is_strict_prefix key p)
        in
        (match Module_trie.set_map trie p_mods dedup with
         | Error _ ->
           assert has_exact_or_desc;
           trie, model
         | Ok trie' ->
           assert (not has_exact_or_desc);
           if has_strict_prefix
           then trie', model
           else (
             let model' =
               Module_name.Map.foldi dedup ~init:model ~f:(fun k v acc ->
                 Map.set acc ~key:(p @ [ Module_name.to_string k ]) ~data:v)
             in
             trie', model')))
;;

let rec assert_no_empty_submaps (t : _ Module_trie.t) =
  Module_name.Map.iter t ~f:(function
    | Module_trie.Leaf _ -> ()
    | Map sub ->
      assert (not (Module_name.Map.is_empty sub));
      assert_no_empty_submaps sub)
;;

let assert_trie_matches trie model queries =
  assert_no_empty_submaps trie;
  List.iter queries ~f:(fun q ->
    let k = to_key q in
    assert (Option.equal Int.equal (Module_trie.find trie k) (Map.find model q));
    assert (Bool.equal (Module_trie.mem trie k) (Map.mem model q)));
  Map.iteri model ~f:(fun ~key ~data ->
    assert (Option.equal Int.equal (Module_trie.find trie (to_key key)) (Some data)));
  let trie_entries =
    Module_trie.foldi trie ~init:[] ~f:(fun k v acc -> (of_key k, v) :: acc)
    |> List.sort ~compare:(fun (a, _) (b, _) -> Path_key.compare a b)
  in
  let model_entries = Map.to_alist model in
  assert (
    List.equal
      (fun (k1, v1) (k2, v2) -> List.equal String.equal k1 k2 && Int.equal v1 v2)
      trie_entries
      model_entries);
  (* mapi passes the exact path key *)
  let mapped = Module_trie.mapi trie ~f:(fun k v -> (List.length (of_key k) * 100) + v) in
  Map.iteri model ~f:(fun ~key ~data ->
    assert (
      Option.equal
        Int.equal
        (Module_trie.find mapped (to_key key))
        (Some ((List.length key * 100) + data))));
  let expected_single =
    match model_entries with
    | [ (_, v) ] -> Some v
    | _ -> None
  in
  assert (Option.equal Int.equal (Module_trie.as_singleton trie) expected_single);
  (* Bidirectional toplevel_only check *)
  let toplevel =
    Module_trie.toplevel_only trie
    |> Module_name.Map.to_list
    |> List.map ~f:(fun (k, v) -> Module_name.to_string k, v)
  in
  let expected_toplevel =
    List.filter_map model_entries ~f:(function
      | [ seg ], v -> Some (seg, v)
      | _ -> None)
  in
  assert (
    List.equal
      (fun (k1, v1) (k2, v2) -> String.equal k1 k2 && Int.equal v1 v2)
      toplevel
      expected_toplevel)
;;

let%quick_test
    ("Module_trie operations, set_map, and merge (including prefix conflicts) match \
      reference model"
     [@config quick_test_config])
  =
  fun ({ ops1; ops2; queries } : Trie_ops.t) ->
  let t1, m1 = apply_ops ops1 in
  let t2, m2 = apply_ops ops2 in
  assert_trie_matches t1 m1 queries;
  assert_trie_matches t2 m2 queries;
  let combine path a b =
    let depth = List.length path in
    match a, b with
    | Some x, Some y -> if (x + y + depth) % 3 = 0 then None else Some (x + y + depth)
    | Some x, None -> if (x + depth) % 3 = 0 then None else Some (x + depth)
    | None, Some y -> if (y + depth) % 3 = 0 then None else Some (y + depth)
    | None, None -> None
  in
  let merged_t = Module_trie.merge t1 t2 ~f:(fun k a b -> combine (of_key k) a b) in
  (* In Module_trie.merge, when one trie has a Leaf at prefix p and the other has
     a Map subtree under p, the Leaf is dropped and the Map subtree is kept. *)
  let m1_eff =
    Map.filter_keys m1 ~f:(fun k1 ->
      not (Map.existsi m2 ~f:(fun ~key:k2 ~data:_ -> is_strict_prefix k1 k2)))
  in
  let m2_eff =
    Map.filter_keys m2 ~f:(fun k2 ->
      not (Map.existsi m1 ~f:(fun ~key:k1 ~data:_ -> is_strict_prefix k2 k1)))
  in
  let merged_m =
    Map.merge m1_eff m2_eff ~f:(fun ~key -> function
      | `Both (x, y) -> combine key (Some x) (Some y)
      | `Left x -> combine key (Some x) None
      | `Right y -> combine key None (Some y))
  in
  assert_trie_matches merged_t merged_m queries
;;
