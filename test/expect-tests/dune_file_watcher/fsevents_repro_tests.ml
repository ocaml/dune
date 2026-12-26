open Stdune
open Fiber.O
open Dune_file_watcher_tests_lib

let () = init ()

let event_to_dyn = function
  | Dune_scheduler.Event.File_watcher_event.Queue_overflow ->
    Dyn.variant "Queue_overflow" []
  | Fs_memo_event event ->
    Dyn.variant "Fs_memo_event" [ Dune_scheduler.Event.Fs_memo_event.to_dyn event ]
;;

let realpath_dir dir =
  let old = Unix.getcwd () in
  Exn.protect
    ~finally:(fun () -> Unix.chdir old)
    ~f:(fun () ->
      Unix.chdir dir;
      Unix.getcwd ())
;;

let%expect_test "retargeting a directory symlink" =
  run_with_watcher
    ~fsevents_debounce:(Time.Span.of_secs 0.)
    ~watch_exclusions:[]
    (fun ~watcher:_ ~flush ~drain_events ->
       let (_ : _) = Fpath.mkdir_p "sym-dir1" in
       let (_ : _) = Fpath.mkdir_p "sym-dir2" in
       Io.write_file_exn (Path.of_string "sym-dir1/a") "v1";
       Io.write_file_exn (Path.of_string "sym-dir2/a") "v2";
       Unix.symlink "sym-dir1" "sym-link";
       let* () = flush () in
       let (_ : _) = drain_events () in
       Unix.symlink "sym-dir2" "sym-link.tmp";
       Unix.rename "sym-link.tmp" "sym-link";
       let* () = flush () in
       let events = drain_events () in
       let has_overflow =
         List.exists events ~f:(function
           | Dune_scheduler.Event.File_watcher_event.Queue_overflow -> true
           | Fs_memo_event _ -> false)
       in
       let covers_link =
         List.exists events ~f:(function
           | Dune_scheduler.Event.File_watcher_event.Queue_overflow -> true
           | Fs_memo_event { path; kind = _ } ->
             Path.equal path (Path.of_string "sym-link"))
       in
       Printf.printf "has-queue-overflow: %b covers-link: %b\n" has_overflow covers_link;
       if (not has_overflow) || not covers_link
       then Printf.printf "  events: %s\n" (Dyn.list event_to_dyn events |> Dyn.to_string);
       Fiber.return ());
  [%expect {| has-queue-overflow: true covers-link: true |}]
;;

let%expect_test "watching a symlinked external directory" =
  let base = Temp.create Dir ~prefix:"dune-fsevents-ext-sym" ~suffix:"" in
  Exn.protect
    ~finally:(fun () -> Temp.destroy Dir base)
    ~f:(fun () ->
      let base_real = realpath_dir (Path.to_string base) in
      let real_dir = Filename.concat base_real "real" in
      let link_dir = Filename.concat base_real "link" in
      Unix.mkdir real_dir 0o755;
      Unix.symlink real_dir link_dir;
      run_with_watcher
        ~fsevents_debounce:(Time.Span.of_secs 0.)
        ~watch_exclusions:[]
        (fun ~watcher ~flush ~drain_events ->
           (match
              Dune_scheduler.File_watcher.add_watch
                watcher
                (Path.external_ (Path.External.of_string link_dir))
            with
            | Ok () -> ()
            | Error `Does_not_exist -> Code_error.raise "add_watch failed" []);
           let* () = flush () in
           let (_ : _) = drain_events () in
           let file_via_link = Filename.concat link_dir "tool" in
           let file_via_real = Filename.concat real_dir "tool" in
           Io.String_path.write_file_exn file_via_link "v1";
           let* () = flush () in
           let events = drain_events () in
           let matches_path expected =
             let expected = Path.external_ (Path.External.of_string expected) in
             List.exists events ~f:(function
               | Dune_scheduler.Event.File_watcher_event.Queue_overflow -> false
               | Fs_memo_event { path; kind = _ } -> Path.equal path expected)
           in
           let matches_link = matches_path file_via_link in
           let matches_real = matches_path file_via_real in
           Printf.printf
             "matches-symlink-path: %b matches-realpath: %b\n"
             matches_link
             matches_real;
           if (not matches_link) || matches_real
           then
             Printf.printf "  events: %s\n" (Dyn.list event_to_dyn events |> Dyn.to_string);
           Fiber.return ()));
  [%expect {| matches-symlink-path: true matches-realpath: false |}]
;;
