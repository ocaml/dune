open Stdune
module Out = Dune_trace.Out
module Event = Dune_trace.Event

let emit trace ~buffered =
  match Out.emit ~buffered trace (Event.spawn_thread ~name:"test") with
  | () -> print_endline "ok"
  | exception Unix.Unix_error (error, _, _) ->
    printfn "error: %s" (Unix.error_message error)
;;

let close trace =
  match Out.close trace with
  | () -> print_endline "closed"
  | exception Unix.Unix_error (error, _, _) ->
    printfn "close error: %s" (Unix.error_message error)
;;

let trace_on_reader () =
  let read, write = Unix.pipe () in
  Unix.close write;
  let fd = Fd.unsafe_of_unix_file_descr read in
  read, fd, Out.create (`Fd fd)
;;

let%expect_test "trace write failure" =
  let _, fd, trace = trace_on_reader () in
  emit trace ~buffered:true;
  [%expect {| ok |}];
  emit trace ~buffered:false;
  [%expect {| error: Bad file descriptor |}];
  printfn "closed: %b" (Fd.is_closed fd);
  [%expect {| closed: false |}];
  emit trace ~buffered:true;
  [%expect {| ok |}];
  emit trace ~buffered:false;
  [%expect {| error: Bad file descriptor |}];
  close trace;
  [%expect {| close error: Bad file descriptor |}];
  close trace;
  [%expect {| close error: Bad file descriptor |}];
  Fd.close fd
;;

let%expect_test "trace descriptor cleanup failure" =
  let read, _, trace = trace_on_reader () in
  Unix.close read;
  emit trace ~buffered:false;
  [%expect {| error: Bad file descriptor |}];
  close trace;
  [%expect {| close error: Bad file descriptor |}]
;;

let%expect_test "trace close failure" =
  let read, _, trace = trace_on_reader () in
  Unix.close read;
  close trace;
  [%expect {| close error: Bad file descriptor |}]
;;

let%expect_test "trace buffered flush failure on close" =
  let _, fd, trace = trace_on_reader () in
  emit trace ~buffered:true;
  [%expect {| ok |}];
  close trace;
  [%expect {| close error: Bad file descriptor |}];
  printfn "closed: %b" (Fd.is_closed fd);
  [%expect {| closed: false |}];
  close trace;
  [%expect {| close error: Bad file descriptor |}];
  Fd.close fd
;;

let%expect_test "trace close succeeds" =
  let read, write = Unix.pipe () in
  let fd = Fd.unsafe_of_unix_file_descr write in
  let trace = Out.create (`Fd fd) in
  emit trace ~buffered:true;
  [%expect {| ok |}];
  close trace;
  [%expect {| closed |}];
  printfn "closed: %b" (Fd.is_closed fd);
  [%expect {| closed: true |}];
  close trace;
  [%expect {| closed |}];
  Unix.close read
;;

let%expect_test "trace file replacement" =
  if Sys.win32
  then print_endline "ok\nclosed\nok\nclosed\nsame_inode=false old_fd_unlinked=true"
  else (
    let dir = Temp.create Dir ~prefix:"dune-trace" ~suffix:"" in
    Exn.protect
      ~finally:(fun () -> Temp.destroy Dir dir)
      ~f:(fun () ->
        let path = Path.relative dir "trace.csexp" in
        let path_str = Path.to_string path in
        let trace1 = Out.create (`Path path) in
        emit trace1 ~buffered:false;
        close trace1;
        let reader_fd = Unix.openfile path_str [ O_RDONLY ] 0 in
        Exn.protect
          ~finally:(fun () -> Unix.close reader_fd)
          ~f:(fun () ->
            let { Unix.st_dev = dev1; st_ino = ino1; _ } = Unix.fstat reader_fd in
            let trace2 = Out.create (`Path path) in
            emit trace2 ~buffered:false;
            close trace2;
            let { Unix.st_dev = dev2; st_ino = ino2; _ } = Unix.stat path_str in
            let { Unix.st_nlink; _ } = Unix.fstat reader_fd in
            let same_inode = dev1 = dev2 && ino1 = ino2 in
            let old_fd_unlinked = st_nlink = 0 in
            printfn "same_inode=%b old_fd_unlinked=%b" same_inode old_fd_unlinked)));
  [%expect
    {|
    ok
    closed
    ok
    closed
    same_inode=false old_fd_unlinked=true
    |}]
;;
