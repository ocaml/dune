open Stdune
open Dune_file_watcher_tests_lib

let%expect_test _ = init ()

let%expect_test _ =
  let watcher, try_to_get_events = create_watcher ~watch_exclusions:[] () in
  let print_events n = print_events ~try_to_get_events ~expected:n in
  (match Dune_scheduler.File_watcher.add_watch watcher (Path.of_string ".") with
   | Error _ -> assert false
   | Ok () -> ());
  Stdio.Out_channel.write_all "x" ~data:"x";
  print_events 2;
  [%expect
    {|
    { path = In_source_tree "x"; kind = Created }
    { path = In_source_tree "x"; kind = File_changed }
    |}];
  (* CR-someday aalekseyev: renaming is not detected *)
  Unix.rename "x" "y";
  print_events 2;
  [%expect
    {|
    { path = In_source_tree "x"; kind = Deleted }
    { path = In_source_tree "y"; kind = Created }
    |}];
  let (_ : _) = Fpath.mkdir_p "d/w" in
  (match Dune_scheduler.File_watcher.add_watch watcher (Path.of_string "d/w") with
   | Error _ -> assert false
   | Ok () -> ());
  Stdio.Out_channel.write_all "d/w/x" ~data:"x";
  print_events 3;
  [%expect
    {|
    { path = In_source_tree "d"; kind = Created }
    { path = In_source_tree "d/w/x"; kind = Created }
    { path = In_source_tree "d/w/x"; kind = File_changed }
    |}];
  Stdio.Out_channel.write_all "d/w/y" ~data:"y";
  print_events 2;
  [%expect
    {|
    { path = In_source_tree "d/w/y"; kind = Created }
    { path = In_source_tree "d/w/y"; kind = File_changed }
    |}]
;;

let%expect_test "atomic writes with O_TMPFILE do not emit spurious watcher events" =
  let watcher, try_to_get_events =
    create_watcher
      ~watch_exclusions:Dune_scheduler.File_watcher.standard_watch_exclusions
      ()
  in
  let (_ : _) = Fpath.mkdir_p "atomic" in
  (match Dune_scheduler.File_watcher.add_watch watcher (Path.of_string "atomic") with
   | Error _ -> Code_error.raise "add_watch failed" []
   | Ok () -> ());
  (match
     Io.with_file_out ~atomic:true (Path.of_string "atomic/aborted") ~f:(fun oc ->
       output_string oc "partial";
       raise Exit)
   with
   | () -> Code_error.raise "expected Exit" []
   | exception Exit -> ());
  Io.write_file_exn ~atomic:true (Path.of_string "atomic/target") "first";
  Io.write_file_exn ~atomic:true (Path.of_string "atomic/target") "second";
  Stdio.Out_channel.write_all "atomic/done" ~data:"done";
  print_events ~try_to_get_events ~expected:4;
  [%expect
    {|
    { path = In_source_tree "atomic/target"; kind = Created }
    { path = In_source_tree "atomic/target"; kind = Created }
    { path = In_source_tree "atomic/done"; kind = Created }
    { path = In_source_tree "atomic/done"; kind = File_changed }
    |}]
;;

let%expect_test "run_with_watcher flushes events" =
  run_with_watcher ~watch_exclusions:[] (fun ~watcher ~flush ~drain_events ->
    let open Fiber.O in
    let (_ : _) = Fpath.mkdir_p "synced" in
    (match Dune_scheduler.File_watcher.add_watch watcher (Path.of_string "synced") with
     | Error _ -> Code_error.raise "add_watch failed" []
     | Ok () -> ());
    let* () = flush () in
    let (_ : _) = drain_events () in
    Io.write_file_exn (Path.of_string "synced/x") "hello";
    let* () = flush () in
    let seen =
      List.exists (drain_events ()) ~f:(function
        | Dune_scheduler.Event.File_watcher_event.Queue_overflow -> true
        | Fs_memo_event { path; kind = _ } -> Path.equal path (Path.of_string "synced/x"))
    in
    Printf.printf "seen: %b\n" seen;
    Fiber.return ());
  [%expect {| seen: true |}]
;;
