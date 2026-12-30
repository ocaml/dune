open! Stdune
open! Memo.O
open Test_helpers.Make ()

(* These tests assert the *shape* of a memoized computation's recorded dependencies - the
   series-parallel Seq/Par/Singleton/Empty structure - by driving each shape through the
   public Memo combinators and reading it back with [Memo.For_tests.get_deps_structured]. *)

let read = Memo.Node.read

let print_deps label m =
  let cell = Memo.lazy_node ~name:"top" (fun () -> m) in
  let () = run (read cell) in
  match Memo.For_tests.get_deps_structured cell with
  | None -> printfn "%s: <none>" label
  | Some dyn -> printfn "%s: %s" label (Dyn.to_string dyn)
;;

let%expect_test "map_reduce_seq consumes a one-shot sequence once" =
  let nodes =
    List.map
      [ "a", 1; "b", 2; "c", 3 ]
      ~f:(fun (name, value) -> Memo.lazy_node ~name (fun () -> Memo.return value))
  in
  let remaining = ref nodes in
  let pulls = ref 0 in
  let rec next () =
    incr pulls;
    match !remaining with
    | [] -> Seq.Nil
    | node :: rest ->
      remaining := rest;
      Seq.Cons (node, next)
  in
  print_deps
    "one-shot"
    (let+ sum = Memo.map_reduce_seq next ~f:read ~empty:0 ~combine:( + ) in
     printfn "sum: %d" sum);
  printfn "pulls: %d" !pulls;
  [%expect
    {|
    sum: 6
    one-shot: Par [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    pulls: 4
    |}]
;;

let%expect_test "map_reduce_seq preserves branch order and sequential sections" =
  let node name = Memo.lazy_node ~name (fun () -> Memo.return ()) in
  let before, after = node "before", node "after" in
  let a, b, c, d = node "a", node "b", node "c", node "d" in
  print_deps
    "empty"
    (Memo.map_reduce_seq Seq.empty ~f:read ~empty:() ~combine:(fun () () -> ()));
  print_deps
    "singleton"
    (Memo.map_reduce_seq (Seq.return a) ~f:read ~empty:() ~combine:(fun () () -> ()));
  print_deps
    "sections"
    (let* () = read before in
     let* () =
       Memo.map_reduce_seq
         (List.to_seq [ a, b; c, d ])
         ~empty:()
         ~combine:(fun () () -> ())
         ~f:(fun (first, second) ->
           let* () = read first in
           let* () =
             if first == a
             then Memo.of_reproducible_fiber (Scheduler.yield ())
             else Memo.return ()
           in
           read second)
     in
     read after);
  [%expect
    {|
    empty: Empty
    singleton: Singleton ("a", ())
    sections: Seq
      [ Singleton ("before", ())
      ; Par
          [ Seq [ Singleton ("a", ()); Singleton ("b", ()) ]
          ; Seq [ Singleton ("c", ()); Singleton ("d", ()) ]
          ]
      ; Singleton ("after", ())
      ]
    |}]
;;

let%expect_test "dependency structure of Memo combinators" =
  let a = Memo.lazy_node ~name:"a" (fun () -> Memo.return ())
  and b = Memo.lazy_node ~name:"b" (fun () -> Memo.return ())
  and c = Memo.lazy_node ~name:"c" (fun () -> Memo.return ()) in
  (* No dependencies. *)
  print_deps "empty" (Memo.return ());
  [%expect {| empty: Empty |}];
  (* A single dependency is a [Singleton], whether discovered by map or bind. *)
  print_deps "map" (Memo.map (read a) ~f:(fun () -> ()));
  [%expect {| map: Singleton ("a", ()) |}];
  print_deps "bind" (Memo.bind (read a) ~f:(fun () -> Memo.return ()));
  [%expect {| bind: Singleton ("a", ()) |}];
  (* Sequential dependencies form a [Seq] in chronological order. *)
  print_deps
    "seq"
    (let* () = read a in
     let* () = read b in
     read c);
  [%expect
    {|
    seq: Seq [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    |}];
  (* A parallel combinator forms a [Par]. *)
  print_deps "par" (Memo.parallel_map [ a; b; c ] ~f:read |> Memo.map ~f:ignore);
  [%expect
    {|
    par: Par [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    |}];
  (* A single-thread parallel section is not wrapped in [Par], and nested [Seq]s are
     flattened, so the result is one flat [Seq] in chronological order. *)
  print_deps
    "flatten_seqs"
    (let* () = read a in
     let* (_ : unit list) =
       Memo.parallel_map [ () ] ~f:(fun () ->
         let* () = read b in
         read c)
     in
     Memo.return ());
  [%expect
    {|
    flatten_seqs: Seq [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    |}];
  (* Empty parallel and sequential sections collapse away, even when nested. *)
  let e = Memo.return () in
  let par m = Memo.map (Memo.all_concurrently [ m; e ]) ~f:ignore in
  let seq m = Memo.map m ~f:(fun () -> ()) in
  print_deps "nested_empty" (seq (par (seq (par e))));
  [%expect {| nested_empty: Empty |}]
;;

let%expect_test "parallel_iter and parallel_iter_seq fast paths and dep shape" =
  let node name = Memo.lazy_node ~name (fun () -> Memo.return ()) in
  let a, b, c = node "a", node "b", node "c" in
  let check label iter =
    print_deps
      (label ^ " all_return")
      (iter [ None; None; None ] ~f:(fun _ -> Memo.return ()));
    print_deps
      (label ^ " one_node")
      (iter [ None; Some a; None ] ~f:(function
         | None -> Memo.return ()
         | Some n -> read n));
    print_deps
      (label ^ " multi_node")
      (iter [ None; Some a; None; Some b; Some c; None ] ~f:(function
         | None -> Memo.return ()
         | Some n -> read n))
  in
  check "parallel_iter" Memo.parallel_iter;
  check "parallel_iter_seq" (fun l ~f -> Memo.parallel_iter_seq (List.to_seq l) ~f);
  [%expect
    {|
    parallel_iter all_return: Empty
    parallel_iter one_node: Singleton ("a", ())
    parallel_iter multi_node: Par [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    parallel_iter_seq all_return: Empty
    parallel_iter_seq one_node: Singleton ("a", ())
    parallel_iter_seq multi_node: Par [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    |}]
;;

let%expect_test "parallel_map preserves order with mixed Return and Memo nodes" =
  let node name v = Memo.lazy_node ~name (fun () -> Memo.return v) in
  let a, b = node "a" 2, node "b" 5 in
  let run_map label items =
    print_deps
      label
      (let+ xs =
         Memo.parallel_map items ~f:(function
           | `Pure v -> Memo.return v
           | `Node n -> read n)
       in
       printfn "%s result: %s" label (Dyn.to_string (Dyn.list Dyn.int xs)))
  in
  run_map "all_pure" [ `Pure 1; `Pure 2; `Pure 3 ];
  run_map "one_node" [ `Pure 1; `Node a; `Pure 3 ];
  run_map "two_nodes" [ `Pure 1; `Node a; `Pure 3; `Pure 4; `Node b; `Pure 6 ];
  [%expect
    {|
    all_pure result: [ 1; 2; 3 ]
    all_pure: Empty
    one_node result: [ 1; 2; 3 ]
    one_node: Singleton ("a", ())
    two_nodes result: [ 1; 2; 3; 4; 5; 6 ]
    two_nodes: Par [ Singleton ("a", ()); Singleton ("b", ()) ]
    |}]
;;

let%expect_test "parallel combinators collect all synchronous exceptions" =
  let collect m =
    match Scheduler.run (Fiber.collect_errors (fun () -> Memo.run m)) with
    | Ok _ -> printfn "Ok"
    | Error exns ->
      List.map exns ~f:(fun exn ->
        match exn.Exn_with_backtrace.exn with
        | Failure s -> s
        | exn -> Printexc.to_string exn)
      |> List.sort ~compare:String.compare
      |> String.concat ~sep:", "
      |> printfn "Errors: %s"
  in
  collect
    (Memo.parallel_iter [ 1; 2; 3; 4 ] ~f:(function
       | 1 | 3 -> Memo.return ()
       | i -> failwith (sprintf "iter-%d" i)));
  collect
    (Memo.parallel_iter_seq
       (List.to_seq [ 1; 2; 3; 4 ])
       ~f:(function
         | 1 | 3 -> Memo.return ()
         | i -> failwith (sprintf "seq-%d" i)));
  collect
    (Memo.parallel_map [ 1; 2; 3; 4 ] ~f:(function
       | (1 | 3) as i -> Memo.return i
       | i -> failwith (sprintf "map-%d" i))
     |> Memo.ignore);
  collect
    (Memo.List.filter_map [ 1; 2; 3; 4 ] ~f:(function
       | 1 -> Memo.return None
       | 3 -> Memo.return (Some 3)
       | i -> failwith (sprintf "filter_map-%d" i))
     |> Memo.ignore);
  collect
    (Memo.List.filter [ 1; 2; 3; 4 ] ~f:(function
       | 1 -> Memo.return false
       | 3 -> Memo.return true
       | i -> failwith (sprintf "filter-%d" i))
     |> Memo.ignore);
  [%expect
    {|
    Errors: iter-2, iter-4
    Errors: seq-2, seq-4
    Errors: map-2, map-4
    Errors: filter_map-2, filter_map-4
    Errors: filter-2, filter-4
    |}]
;;

let%expect_test "Memo.List.iter runs in parallel" =
  let node name v = Memo.lazy_node ~name (fun () -> Memo.return v) in
  let a = node "a" () in
  let b = node "b" () in
  let c = node "c" () in
  print_deps "iter" (Memo.List.iter [ a; b; c ] ~f:read);
  [%expect
    {|
    iter: Par [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    |}]
;;

let%expect_test "Memo.List.filter_map runs in parallel and preserves order" =
  let node name v = Memo.lazy_node ~name (fun () -> Memo.return v) in
  let opt_a = node "oa" (Some 10) in
  let opt_b = node "ob" None in
  let opt_c = node "oc" (Some 30) in
  print_deps
    "filter_map_all_none"
    (let+ xs = Memo.List.filter_map [ 1; 2; 3 ] ~f:(fun _ -> Memo.return None) in
     printfn "filter_map_all_none result: %s" (Dyn.to_string (Dyn.list Dyn.int xs)));
  print_deps
    "filter_map_one_node"
    (let+ xs =
       Memo.List.filter_map
         [ `Pure (Some 1); `Pure None; `Node opt_a; `Pure (Some 2) ]
         ~f:(function
           | `Pure v -> Memo.return v
           | `Node n -> read n)
     in
     printfn "filter_map_one_node result: %s" (Dyn.to_string (Dyn.list Dyn.int xs)));
  print_deps
    "filter_map_one_node_none"
    (let+ xs =
       Memo.List.filter_map
         [ `Pure (Some 1); `Node opt_b; `Pure (Some 2) ]
         ~f:(function
           | `Pure v -> Memo.return v
           | `Node n -> read n)
     in
     printfn "filter_map_one_node_none result: %s" (Dyn.to_string (Dyn.list Dyn.int xs)));
  print_deps
    "filter_map_multi"
    (let+ xs =
       Memo.List.filter_map
         [ `Pure None
         ; `Pure (Some 1)
         ; `Node opt_a
         ; `Node opt_b
         ; `Pure (Some 20)
         ; `Node opt_c
         ; `Pure None
         ]
         ~f:(function
           | `Pure v -> Memo.return v
           | `Node n -> read n)
     in
     printfn "filter_map_multi result: %s" (Dyn.to_string (Dyn.list Dyn.int xs)));
  [%expect
    {|
    filter_map_all_none result: []
    filter_map_all_none: Empty
    filter_map_one_node result: [ 1; 10; 2 ]
    filter_map_one_node: Singleton ("oa", ())
    filter_map_one_node_none result: [ 1; 2 ]
    filter_map_one_node_none: Singleton ("ob", ())
    filter_map_multi result: [ 1; 10; 20; 30 ]
    filter_map_multi: Par [ Singleton ("oa", ()); Singleton ("ob", ()); Singleton ("oc", ()) ]
    |}]
;;

let%expect_test "Memo.List.filter runs in parallel and preserves order" =
  let node name v = Memo.lazy_node ~name (fun () -> Memo.return v) in
  let a = node "a" true in
  let b = node "b" false in
  let c = node "c" true in
  let ids xs = List.map xs ~f:(function `Pure (id, _) | `Node (id, _) -> id) in
  print_deps
    "filter_all_false"
    (let+ xs = Memo.List.filter [ 1; 2; 3 ] ~f:(fun _ -> Memo.return false) in
     printfn "filter_all_false result: %s" (Dyn.to_string (Dyn.list Dyn.int xs)));
  print_deps
    "filter_one_node_true"
    (let+ xs =
       Memo.List.filter
         [ `Pure (1, true); `Pure (2, false); `Node (3, a); `Pure (4, true) ]
         ~f:(function
           | `Pure (_, keep) -> Memo.return keep
           | `Node (_, n) -> read n)
     in
     printfn "filter_one_node_true result: %s" (Dyn.to_string (Dyn.list Dyn.int (ids xs))));
  print_deps
    "filter_one_node_false"
    (let+ xs =
       Memo.List.filter
         [ `Pure (1, true); `Node (2, b); `Pure (3, true) ]
         ~f:(function
           | `Pure (_, keep) -> Memo.return keep
           | `Node (_, n) -> read n)
     in
     printfn
       "filter_one_node_false result: %s"
       (Dyn.to_string (Dyn.list Dyn.int (ids xs))));
  print_deps
    "filter_multi"
    (let+ xs =
       Memo.List.filter
         [ `Pure (1, true)
         ; `Pure (2, false)
         ; `Node (3, a)
         ; `Node (4, b)
         ; `Pure (5, true)
         ; `Node (6, c)
         ]
         ~f:(function
           | `Pure (_, keep) -> Memo.return keep
           | `Node (_, n) -> read n)
     in
     printfn "filter_multi result: %s" (Dyn.to_string (Dyn.list Dyn.int (ids xs))));
  [%expect
    {|
    filter_all_false result: []
    filter_all_false: Empty
    filter_one_node_true result: [ 1; 3; 4 ]
    filter_one_node_true: Singleton ("a", ())
    filter_one_node_false result: [ 1; 3 ]
    filter_one_node_false: Singleton ("b", ())
    filter_multi result: [ 1; 3; 5; 6 ]
    filter_multi: Par [ Singleton ("a", ()); Singleton ("b", ()); Singleton ("c", ()) ]
    |}]
;;
