open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 5_000
  ; sizes = Sequence.cycle_list_exn (List.init 20 ~f:Fn.id)
  }
;;

module Graph_case = struct
  type t =
    { n : int
    ; edges : int list array
    ; roots : int list
    ; key_mod : int
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 18 in
    let* acyclic_bias = Gen.bool in
    let* edge_lists =
      Gen.all
        (List.init n ~f:(fun u ->
           if acyclic_bias && u = 0
           then Gen.return []
           else
             let* deg = Gen.int_uniform_inclusive 0 (Int.min 4 n) in
             Gen.list_with_length
               ~length:deg
               (if acyclic_bias
                then Gen.int_uniform_inclusive 0 (u - 1)
                else Gen.int_uniform_inclusive 0 (n - 1))))
    in
    let* num_roots = Gen.int_uniform_inclusive 0 (Int.min 8 (n + 2)) in
    let* roots =
      if n = 0
      then Gen.return []
      else Gen.list_with_length ~length:num_roots (Gen.int_uniform_inclusive 0 (n - 1))
    in
    (* Mostly identity keys (key_mod = n), sometimes aliased keys *)
    let+ key_mod =
      if n <= 1
      then Gen.return (Int.max 1 n)
      else Gen.weighted_union [ 4.0, Gen.return n; 1.0, Gen.int_uniform_inclusive 1 n ]
    in
    { n; edges = Array.of_list edge_lists; roots; key_mod }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { n; edges; roots; key_mod } ->
      let shrink_roots =
        Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) roots
        |> Sequence.map ~f:(fun r -> { n; edges; roots = r; key_mod })
      in
      let shrink_n =
        if n <= 1
        then Sequence.empty
        else (
          let n' = n - 1 in
          let edges' =
            Array.init n' ~f:(fun i -> List.filter edges.(i) ~f:(fun v -> v < n'))
          in
          let roots' = List.filter roots ~f:(fun v -> v < n') in
          Sequence.singleton
            { n = n'; edges = edges'; roots = roots'; key_mod = Int.min key_mod n' })
      in
      let drop_edge =
        Sequence.range 0 n
        |> Sequence.concat_map ~f:(fun u ->
          match edges.(u) with
          | [] -> Sequence.empty
          | _ :: rest ->
            let edges' = Array.copy edges in
            edges'.(u) <- rest;
            Sequence.singleton { n; edges = edges'; roots; key_mod })
      in
      Sequence.concat (Sequence.of_list [ shrink_n; shrink_roots; drop_edge ]))
  ;;
end

let reachable_and_has_cycle ~n ~edges ~roots =
  (* 0 = unvisited, 1 = visiting, 2 = done *)
  let state = Array.create ~len:n 0 in
  let has_cycle = ref false in
  let rec dfs u =
    match state.(u) with
    | 2 -> ()
    | 1 -> has_cycle := true
    | _ ->
      state.(u) <- 1;
      List.iter edges.(u) ~f:dfs;
      state.(u) <- 2
  in
  List.iter roots ~f:dfs;
  let reachable =
    List.init n ~f:Fn.id
    |> List.filter ~f:(fun u -> state.(u) <> 0)
    |> Set.of_list (module Int)
  in
  reachable, !has_cycle
;;

let%quick_test
    ("Top_closure produces valid topological orders or genuine cycles"
     [@config quick_test_config])
  =
  fun ({ n; edges; roots; key_mod } : Graph_case.t) ->
  (* 1. Identity key: exact graph model check *)
  let reachable, has_cycle = reachable_and_has_cycle ~n ~edges ~roots in
  (match
     Stdune.Top_closure.Int.top_closure ~key:Fn.id ~deps:(fun u -> edges.(u)) roots
   with
   | Ok order ->
     assert (not has_cycle);
     let order_set = Set.of_list (module Int) order in
     assert (Int.equal (List.length order) (Set.length order_set));
     assert (Set.equal order_set reachable);
     let pos = Array.create ~len:n (-1) in
     List.iteri order ~f:(fun i u -> pos.(u) <- i);
     List.iter order ~f:(fun u ->
       List.iter edges.(u) ~f:(fun dep ->
         assert (pos.(dep) >= 0);
         assert (pos.(dep) < pos.(u))))
   | Error path ->
     assert has_cycle;
     assert (List.length path >= 2);
     assert (List.mem roots (List.hd_exn path) ~equal:Int.equal);
     let rec check_edges = function
       | [] | [ _ ] -> ()
       | u :: (v :: _ as rest) ->
         assert (List.mem edges.(u) v ~equal:Int.equal);
         check_edges rest
     in
     check_edges path;
     let prefix = List.drop_last_exn path in
     let last = List.last_exn path in
     (* Every node before the closing node is distinct, and [last] appears in [prefix] *)
     assert (not (List.contains_dup prefix ~compare:Int.compare));
     assert (List.mem prefix last ~equal:Int.equal));
  (* 2. Key aliasing: every output key is unique and every returned cycle closes on key *)
  if key_mod < n
  then (
    let key u = u % key_mod in
    match Stdune.Top_closure.Int.top_closure ~key ~deps:(fun u -> edges.(u)) roots with
    | Ok order ->
      let keys = List.map order ~f:key in
      assert (not (List.contains_dup keys ~compare:Int.compare));
      let pos = Hashtbl.create (module Int) in
      List.iteri order ~f:(fun i u -> Hashtbl.set pos ~key:(key u) ~data:i);
      List.iter order ~f:(fun u ->
        List.iter edges.(u) ~f:(fun dep ->
          let p_dep = Hashtbl.find_exn pos (key dep) in
          let p_u = Hashtbl.find_exn pos (key u) in
          assert (p_dep < p_u)))
    | Error path ->
      assert (List.length path >= 2);
      let keys = List.map path ~f:key in
      let prefix_keys = List.drop_last_exn keys in
      let last_key = List.last_exn keys in
      assert (not (List.contains_dup prefix_keys ~compare:Int.compare));
      assert (List.mem prefix_keys last_key ~equal:Int.equal))
;;
