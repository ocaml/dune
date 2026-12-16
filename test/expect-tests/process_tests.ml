open Stdune
open Dune_engine
open Dune_scheduler

let go =
  let config =
    Clflags.display := Short;
    { Scheduler.Config.concurrency = 1
    ; print_ctrl_c_warning = true
    ; watch_exclusions = []
    }
  in
  Scheduler.Run.go config ~file_watcher:No_watcher
;;

let true_ = Bin.which "true" ~path:(Env_path.path Env.initial) |> Option.value_exn

let dtemp_dir purpose =
  let env = Dune_engine.For_tests.Dtemp.add_to_env Env.empty ~purpose in
  Env.get env Env.Var.temp_dir |> Option.value_exn |> Path.of_string
;;

let%expect_test "action and Dune temporary directories" =
  let dune_dir = dtemp_dir Internal_job in
  let action_dir = dtemp_dir (Build_job None) in
  let dune_file = Dune_engine.For_tests.Dtemp.file ~prefix:"dune" ~suffix:"file" in
  let action_file = Path.relative action_dir "action-file" in
  Io.write_file_exn action_file "";
  let exists path = Fpath.exists (Path.to_string path) in
  Printf.printf "same directory: %b\n" (Path.equal dune_dir action_dir);
  Printf.printf
    "Dune file uses Dune directory: %b\n"
    (Path.equal dune_dir (Path.parent_exn dune_file));
  Printf.printf "files before clear: %b %b\n" (exists dune_file) (exists action_file);
  Dune_engine.For_tests.Dtemp.clear ();
  Printf.printf "files after clear: %b %b\n" (exists dune_file) (exists action_file);
  [%expect
    {|
    same directory: false
    Dune file uses Dune directory: true
    files before clear: true true
    files after clear: false false
    |}]
;;

let%expect_test "null input" =
  let stdin_from = Process.(Io.null In) in
  let run () = Process.run ~display:Quiet ~stdin_from Strict true_ [] in
  let _res = go run in
  [%expect {||}]
;;

let%expect_test "null output" =
  let stdout_to = Process.(Io.null Out) in
  let stderr_to = Process.(Io.null Out) in
  let run () = Process.run ~display:Quiet ~stdout_to ~stderr_to Strict true_ [] in
  let _res = go run in
  [%expect {||}]
;;

let%expect_test "captured output truncation" =
  let path = Temp.create File ~prefix:"dune" ~suffix:"output" in
  Exn.protect
    ~finally:(fun () -> Temp.destroy File path)
    ~f:(fun () ->
      let read contents limit =
        Stdune.Io.write_file_exn path contents;
        Process.For_tests.read_captured_output path ~limit
      in
      Printf.printf "empty: %S\n" (read "" 0);
      Printf.printf "under limit: %S\n" (read "short\n" 100);
      Printf.printf "at limit: %S\n" (read "short\n" 6);
      Printf.printf "over limit: %S\n" (read "short\n" 5);
      Printf.printf "zero limit: %S\n" (read "short\n" 0);
      Printf.printf "single line: %S\n" (read (String.make 100 'x') 30);
      let lines =
        List.init 100 ~f:(fun i -> sprintf "%02d\n" i) |> String.concat ~sep:""
      in
      Printf.printf "lines:\n%s" (read lines 40);
      Printf.printf
        "long lines: %S\n"
        (read (String.make 100 'x' ^ "\n" ^ String.make 100 'y') 30);
      let overlapping =
        List.init 20 ~f:(fun i -> sprintf "%02d\n" i) |> String.concat ~sep:""
      in
      Printf.printf "overlapping windows:\n%s" (read overlapping 40);
      [%expect
        {|
        empty: ""
        under limit: "short\n"
        at limit: "short\n"
        over limit: "\n...TRUNCATED BY DUNE...\n"
        zero limit: "\n...TRUNCATED BY DUNE...\n"
        single line: "xxxxx\n...TRUNCATED BY DUNE...\n"
        lines:
        00
        01
        02
        03
        04
        05
        06
        ...TRUNCATED BY DUNE...
        93
        94
        95
        96
        97
        98
        99
        long lines: "xxxxx\n...TRUNCATED BY DUNE...\n"
        overlapping windows:
        00
        01
        02
        03
        04
        05
        06
        ...TRUNCATED BY DUNE...
        13
        14
        15
        16
        17
        18
        19
        |}])
;;

let%expect_test "truncation with long lines around the cut points" =
  let path = Temp.create File ~prefix:"dune" ~suffix:"output" in
  Exn.protect
    ~finally:(fun () -> Temp.destroy File path)
    ~f:(fun () ->
      let contents =
        "header\n" ^ String.make 40 'x' ^ "\nmiddle\n" ^ String.make 40 'y' ^ "\ntail\n"
      in
      Stdune.Io.write_file_exn path contents;
      print_string (Process.For_tests.read_captured_output path ~limit:30);
      [%expect
        {|
        header
        xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
        ...TRUNCATED BY DUNE...
        yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy
        tail
        |}])
;;
