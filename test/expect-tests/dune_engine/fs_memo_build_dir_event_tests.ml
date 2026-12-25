open Stdune

let () = Dune_tests_common.init ()
let run memo = Fiber.run (Memo.run memo) ~iter:(fun () -> failwith "deadlock")

let read_exists =
  Memo.create
    "read_exists"
    ~input:(module Path.Outside_build_dir)
    Dune_engine.Fs_memo.file_exists
;;

let read_contents =
  Memo.create
    "read_contents"
    ~input:(module Path.Outside_build_dir)
    Dune_engine.Fs_memo.file_contents
;;

let%expect_test "handle_fs_event on a path inside _build" =
  Path.mkdir_p (Path.build Path.Build.root);
  let build_path name = Path.Build.relative Path.Build.root name in
  let as_external path =
    Path.Outside_build_dir.External
      (Path.External.of_string (Path.to_absolute_filename path))
  in
  let created_path = Path.build (build_path "created-file") in
  let created_external = as_external created_path in
  let modified_path = Path.build (build_path "modified-file") in
  let modified_external = as_external modified_path in
  Io.write_file_exn modified_path "before";
  Memo.reset Memo.Invalidation.empty;
  let exists_before = run (Memo.exec read_exists created_external) in
  let contents_before = run (Memo.exec read_contents modified_external) in
  Io.write_file_exn created_path "hello";
  Io.write_file_exn modified_path "after-change";
  let inv_created =
    Dune_engine.Fs_memo.handle_fs_event
      (Dune_scheduler.Event.Fs_memo_event.create ~kind:Created ~path:created_path)
  in
  let inv_modified =
    Dune_engine.Fs_memo.handle_fs_event
      (Dune_scheduler.Event.Fs_memo_event.create ~kind:File_changed ~path:modified_path)
  in
  Memo.reset (Memo.Invalidation.combine inv_created inv_modified);
  let exists_after = run (Memo.exec read_exists created_external) in
  let contents_after = run (Memo.exec read_contents modified_external) in
  Printf.printf
    "created: before=%b invalidation_empty=%b after=%b\n"
    exists_before
    (Memo.Invalidation.is_empty inv_created)
    exists_after;
  Printf.printf
    "modified: before=%s invalidation_empty=%b after=%s\n"
    contents_before
    (Memo.Invalidation.is_empty inv_modified)
    contents_after;
  (* BUG: events on paths inside _build are ignored, even when their absolute
     location is tracked as an external input. *)
  [%expect
    {|
    created: before=false invalidation_empty=true after=false
    modified: before=before invalidation_empty=true after=before
    |}]
;;
