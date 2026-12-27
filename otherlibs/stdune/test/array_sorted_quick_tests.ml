open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module SArray = Stdune.Array
module Sorted = SArray.Sorted.Make (Stdune.Int)

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 4_000
  ; sizes = Sequence.cycle_list_exn (List.init 24 ~f:Fn.id)
  }
;;

let gen_small_int =
  Gen.weighted_union
    [ 5.0, Gen.int_uniform_inclusive (-12) 12
    ; 2.0, Gen.int_uniform_inclusive (-200) 200
    ; 1.0, Gen.of_list [ Int.min_value; -1; 0; 1; Int.max_value ]
    ]
;;

let gen_int_list =
  let* len =
    Gen.weighted_union
      [ 2.0, Gen.of_list [ 0; 1; 2 ]
      ; 5.0, Gen.int_uniform_inclusive 0 20
      ; 2.0, Gen.int_uniform_inclusive 21 64
      ]
  in
  Gen.list_with_length ~length:len gen_small_int
;;

module Int_pair_lists = struct
  type t = int list * int list * int [@@deriving sexp_of]

  let quickcheck_generator =
    let* xs = gen_int_list in
    let* ys =
      Gen.weighted_union
        [ 3.0, gen_int_list
        ; (* equal but distinct allocation *)
          2.0, Gen.return (List.rev xs)
        ; (* subset *)
          2.0, Gen.return (List.filter xs ~f:(fun x -> x % 2 = 0))
        ; (* disjoint *)
          ( 2.0
          , Gen.map gen_int_list ~f:(fun zs ->
              let s = Set.of_list (module Int) xs in
              List.filter zs ~f:(fun z -> not (Set.mem s z))) )
        ]
    in
    let+ probe = gen_small_int in
    xs, ys, probe
  ;;

  let quickcheck_shrinker = [%quickcheck.shrinker: int list * int list * int]
end

let is_strictly_sorted xs =
  let rec loop = function
    | [] | [ _ ] -> true
    | a :: (b :: _ as rest) -> a < b && loop rest
  in
  loop xs
;;

let%quick_test ("Array.Sorted.Set matches Base.Set" [@config quick_test_config]) =
  fun ((xs, ys, probe) : Int_pair_lists.t) ->
  let module S = Sorted.Set in
  let sa = S.of_list xs in
  let sb = S.of_list ys in
  let ra = Set.of_list (module Int) xs in
  let rb = Set.of_list (module Int) ys in
  assert (is_strictly_sorted (S.to_list sa));
  assert (is_strictly_sorted (S.to_list sb));
  assert (List.equal Int.equal (S.to_list sa) (Set.to_list ra));
  assert (S.equal sa (S.of_sorted_list (List.sort xs ~compare:Int.compare)));
  assert (Bool.equal (S.is_empty sa) (Set.is_empty ra));
  assert (Int.equal (S.length sa) (Set.length ra));
  assert (Option.equal Int.equal (S.choose sa) (Set.min_elt ra));
  assert (Bool.equal (S.mem sa probe) (Set.mem ra probe));
  List.iter xs ~f:(fun x ->
    assert (S.mem sa x);
    assert (Bool.equal (S.mem sa (x + 1)) (Set.mem ra (x + 1)));
    assert (Bool.equal (S.mem sa (x - 1)) (Set.mem ra (x - 1))));
  assert (Bool.equal (S.equal sa sb) (Set.equal ra rb));
  assert (Bool.equal (S.is_subset sa ~of_:sb) (Set.is_subset ra ~of_:rb));
  assert (Bool.equal (S.is_subset sb ~of_:sa) (Set.is_subset rb ~of_:ra));
  assert (Bool.equal (S.are_disjoint sa sb) (Set.are_disjoint ra rb));
  let u = S.union sa sb in
  assert (is_strictly_sorted (S.to_list u));
  assert (List.equal Int.equal (S.to_list u) (Set.to_list (Set.union ra rb)));
  let d = S.diff sa sb in
  assert (is_strictly_sorted (S.to_list d));
  assert (List.equal Int.equal (S.to_list d) (Set.to_list (Set.diff ra rb)));
  let pred x = x % 2 = 0 in
  let flt = S.filter sa ~f:pred in
  assert (is_strictly_sorted (S.to_list flt));
  assert (List.equal Int.equal (S.to_list flt) (Set.to_list (Set.filter ra ~f:pred)));
  assert (phys_equal (S.filter sa ~f:(fun _ -> true)) sa);
  assert (
    List.equal
      Int.equal
      (S.fold sa ~init:[] ~f:(fun x acc -> x :: acc) |> List.rev)
      (Set.to_list ra));
  assert (
    List.equal
      Int.equal
      (S.to_list_map sa ~f:(fun x -> x + 1))
      (List.map (Set.to_list ra) ~f:(fun x -> x + 1)));
  assert (
    List.equal
      Int.equal
      (S.to_list_filter_map sa ~f:(fun x -> if pred x then Some (x + 1) else None))
      (List.filter_map (Set.to_list ra) ~f:(fun x ->
         if pred x then Some (x + 1) else None)))
;;

module Assoc_pair = struct
  type t = (int * int) list * (int * int) list * int [@@deriving sexp_of]

  let gen_assoc =
    let* keys = gen_int_list in
    let unique_keys = Set.of_list (module Int) keys |> Set.to_list in
    let+ pairs =
      Gen.all
        (List.map unique_keys ~f:(fun k ->
           let+ v = gen_small_int in
           k, v))
    in
    List.sort pairs ~compare:(fun (_, v1) (_, v2) -> Int.compare v1 v2)
  ;;

  let quickcheck_generator =
    let* xs = gen_assoc in
    let* ys =
      Gen.weighted_union
        [ 3.0, gen_assoc
        ; (* equal content, different input order *)
          2.0, Gen.return (List.rev xs)
        ; (* same keys, slightly perturbed values *)
          ( 2.0
          , Gen.return (List.mapi xs ~f:(fun i (k, v) -> k, if i = 0 then v + 1 else v)) )
        ]
    in
    let+ probe = gen_small_int in
    xs, ys, probe
  ;;

  let quickcheck_shrinker =
    [%quickcheck.shrinker: (int * int) list * (int * int) list * int]
    |> Shrink.filter ~f:(fun (xs, ys, _) ->
      (not (List.contains_dup (List.map xs ~f:fst) ~compare:Int.compare))
      && not (List.contains_dup (List.map ys ~f:fst) ~compare:Int.compare))
  ;;
end

let%quick_test ("Array.Sorted.Map matches Base.Map" [@config quick_test_config]) =
  fun ((xs, ys, probe) : Assoc_pair.t) ->
  let module M = Sorted.Map in
  let ma = M.of_list_exn xs in
  let mb = M.of_list_exn ys in
  let ra = Map.of_alist_exn (module Int) xs in
  let rb = Map.of_alist_exn (module Int) ys in
  let pair_eq (k1, v1) (k2, v2) = Int.equal k1 k2 && Int.equal v1 v2 in
  assert (is_strictly_sorted (Sorted.Set.to_list (M.keys ma)));
  assert (List.equal pair_eq (M.to_list ma) (Map.to_alist ra));
  assert (M.equal ma (M.of_sorted_list_exn (Map.to_alist ra)) ~equal:Int.equal);
  assert (Bool.equal (M.is_empty ma) (Map.is_empty ra));
  assert (Option.equal pair_eq (M.choose ma) (Map.min_elt ra));
  assert (Option.equal Int.equal (M.choose_key ma) (Map.min_elt ra |> Option.map ~f:fst));
  assert (Bool.equal (M.mem ma probe) (Map.mem ra probe));
  assert (Option.equal Int.equal (M.find ma probe) (Map.find ra probe));
  List.iter xs ~f:(fun (k, v) ->
    assert (M.mem ma k);
    assert (Option.equal Int.equal (M.find ma k) (Some v));
    assert (Option.equal Int.equal (M.find ma (k + 1)) (Map.find ra (k + 1)));
    assert (Option.equal Int.equal (M.find ma (k - 1)) (Map.find ra (k - 1))));
  let u = M.union_left_biased ma mb in
  let ru = Map.merge_skewed ra rb ~combine:(fun ~key:_ v1 _v2 -> v1) in
  assert (List.equal pair_eq (M.to_list u) (Map.to_alist ru));
  assert (Bool.equal (M.equal ma mb ~equal:Int.equal) (Map.equal Int.equal ra rb));
  assert (List.equal Int.equal (M.values ma) (Map.data ra));
  assert (List.equal Int.equal (Sorted.Set.to_list (M.keys ma)) (Map.keys ra));
  let from_set = M.of_set (M.keys ma) ~f:(fun k -> k * 2) in
  assert (
    List.equal
      pair_eq
      (M.to_list from_set)
      (List.map (Map.keys ra) ~f:(fun k -> k, k * 2)));
  let pred v = v > 0 in
  assert (Bool.equal (M.exists ma ~f:pred) (Map.exists ra ~f:pred));
  assert (
    List.equal
      pair_eq
      (M.foldi ma ~init:[] ~f:(fun k v acc -> (k, v) :: acc) |> List.rev)
      (Map.to_alist ra));
  assert (
    List.equal
      pair_eq
      (M.mapi ma ~f:(fun k v -> k + v) |> M.to_list)
      (Map.mapi ra ~f:(fun ~key ~data -> key + data) |> Map.to_alist));
  let fm k v = if (k + v) % 2 = 0 then Some (k - v) else None in
  assert (
    List.equal
      pair_eq
      (M.filter_mapi ma ~f:fm |> M.to_list)
      (Map.filter_mapi ra ~f:(fun ~key ~data -> fm key data) |> Map.to_alist));
  assert (List.equal pair_eq (Stdlib.List.of_seq (M.to_seq ma)) (Map.to_alist ra))
;;
