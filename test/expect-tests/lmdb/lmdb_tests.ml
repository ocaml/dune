open Stdune

let%expect_test "reader catches Map_resized and recovers via set_map_size 0" =
  let dir = Temp.create Dir ~prefix:"lmdb-resize-test-" ~suffix:"" in
  let path = Path.to_string dir in
  let initial_size = 64 * 1024 in
  let rw = Lmdb.Env.create Lmdb.Rw ~map_size:initial_size ~max_maps:2 path in
  let open_map env txn =
    Lmdb.Map.create
      Lmdb.Map.Nodup
      ~key:Lmdb.Conv.string
      ~value:Lmdb.Conv.string
      ~txn
      ~name:"kv"
      env
  in
  let rw_map =
    match Lmdb.Txn.go Lmdb.Rw rw (fun txn -> open_map rw txn) with
    | Some m -> m
    | None -> failwith "txn aborted"
  in
  let ro = Lmdb.Env.create Lmdb.Ro ~max_maps:2 path in
  let ro_map =
    match
      Lmdb.Txn.go Lmdb.Ro ro (fun txn ->
        Lmdb.Map.open_existing
          Lmdb.Map.Nodup
          ~key:Lmdb.Conv.string
          ~value:Lmdb.Conv.string
          ~txn
          ~name:"kv"
          ro)
    with
    | Some m -> m
    | None -> failwith "ro txn aborted"
  in
  let payload = String.make (16 * 1024) 'a' in
  let saw_map_full = ref false in
  let rec write_all () =
    match
      Lmdb.Txn.go Lmdb.Rw rw (fun txn ->
        for i = 0 to 15 do
          Lmdb.Map.set rw_map ~txn (Printf.sprintf "k%02d" i) payload
        done)
    with
    | Some () -> ()
    | None -> failwith "write aborted"
    | exception Lmdb.Map_full ->
      saw_map_full := true;
      let cur = (Lmdb.Env.info rw).map_size in
      Lmdb.Env.set_map_size rw (cur * 2);
      write_all ()
  in
  write_all ();
  Printf.printf "saw Map_full: %b\n" !saw_map_full;
  (match Lmdb.Txn.go Lmdb.Ro ro (fun txn -> Lmdb.Map.get ro_map ~txn "k15") with
   | _ -> print_endline "unexpectedly succeeded without Map_resized"
   | exception (Lmdb.Map_resized as exn) ->
     Printf.printf "caught: %s\n" (Printexc.to_string exn);
     Lmdb.Env.set_map_size ro 0;
     (match Lmdb.Txn.go Lmdb.Ro ro (fun txn -> Lmdb.Map.get ro_map ~txn "k15") with
      | Some v -> Printf.printf "recovered len: %d\n" (String.length v)
      | None -> print_endline "ro txn aborted"));
  Lmdb.Env.close ro;
  Lmdb.Env.close rw;
  [%expect
    {|
    saw Map_full: true
    caught: Lmdb.Map_resized
    recovered len: 16384
    |}]
;;
