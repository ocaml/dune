open Stdune

(* Avoid running inherited [at_exit] hooks in forked children. *)
external sys_exit : int -> 'a = "caml_sys_exit"

let sleep_forever () =
  while true do
    Unix.sleep max_int
  done
;;

let wait_no_eintr pid =
  let rec loop () =
    match Proc.wait (Pid pid) [] with
    | Some _ -> ()
    | None -> Code_error.raise "child process disappeared" []
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ()
;;

let read_until_eof fd =
  let buffer = Bytes.create 1 in
  let rec loop () =
    match Unix.read fd buffer 0 1 with
    | 0 -> Unix.close fd
    | _ -> loop ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ()
;;

let fork_child_with_grandchild () =
  let read_fd, write_fd = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
    (match
       Unix.close read_fd;
       let child_read_fd, child_write_fd = Unix.pipe () in
       match Unix.fork () with
       | 0 ->
         Unix.close write_fd;
         Unix.close child_write_fd;
         read_until_eof child_read_fd;
         sys_exit 0
       | grandchild ->
         Unix.close child_read_fd;
         let oc = Unix.out_channel_of_descr write_fd in
         Printf.fprintf oc "%d\n%!" grandchild;
         close_out oc;
         sleep_forever ()
     with
     | _ -> sys_exit 1)
  | child ->
    let child = Pid.of_int_exn child in
    Unix.close write_fd;
    let ic = Unix.in_channel_of_descr read_fd in
    let grandchild = input_line ic |> Int.of_string_exn |> Pid.of_int_exn in
    close_in ic;
    child, grandchild
;;

let cleanup_child_tree (child, _grandchild) =
  Pid.kill_exn child `Pid Kill;
  wait_no_eintr child
;;

let children_contain_only_child ~child ~grandchild =
  let self = Pid.me () in
  let rec loop attempts_left =
    match Proc.Linux.Process_tree.children_of self with
    | Error _ -> Error ()
    | Ok children ->
      if Pid.Set.mem children child && not (Pid.Set.mem children grandchild)
      then Ok true
      else if attempts_left = 0
      then Ok false
      else (
        Unix.sleepf 0.01;
        loop (attempts_left - 1))
  in
  loop 100
;;

let%expect_test "Linux process tree direct children" =
  let child_tree = fork_child_with_grandchild () in
  Fun.protect
    ~finally:(fun () -> cleanup_child_tree child_tree)
    (fun () ->
       let child, grandchild = child_tree in
       match children_contain_only_child ~child ~grandchild with
       | Error () -> print_endline "error reading process tree"
       | Ok found -> printfn "found direct child only: %b" found);
  [%expect {| found direct child only: true |}]
;;

let%expect_test "PATH lookup skips non-executable files" =
  let root = Temp.create Dir ~prefix:"which" ~suffix:"test" in
  let first_dir = Path.relative root "first" in
  let second_dir = Path.relative root "second" in
  Path.mkdir_p first_dir;
  Path.mkdir_p second_dir;
  let first = Path.relative first_dir "tool" in
  let second = Path.relative second_dir "tool" in
  Io.write_file_exn first "";
  Io.write_file_exn second "";
  Unix.chmod (Path.to_string first) 0o644;
  Unix.chmod (Path.to_string second) 0o755;
  (match Bin.which ~path:[ first_dir; second_dir ] "tool" with
   | Some selected when Path.equal selected first ->
     print_endline "selected non-executable candidate"
   | Some selected when Path.equal selected second -> print_endline "selected executable"
   | Some _ | None -> print_endline "unexpected result");
  [%expect {| selected executable |}]
;;

let%expect_test "reading a zero-sized procfs directory" =
  let path = "/proc/self" in
  let { Unix.st_kind; st_size; _ } = Unix.stat path in
  printfn "directory: %b" (st_kind = S_DIR);
  printfn "reported size: %d" st_size;
  (match Io.String_path.read_file path with
   | Ok contents -> printfn "read: %S" contents
   | Error `Is_a_dir -> print_endline "read: Is_a_dir"
   | Error `Not_found -> print_endline "read: Not_found"
   | Error (`Other exn) -> raise exn);
  [%expect
    {|
    directory: true
    reported size: 0
    read: Is_a_dir
    |}]
;;

let%expect_test "Linux process tree reports missing roots" =
  (match Proc.Linux.Process_tree.children_of (Pid.of_int_exn max_int) with
   | Ok _ -> print_endline "unexpected success"
   | Error _ -> print_endline "error");
  [%expect {| error |}]
;;
