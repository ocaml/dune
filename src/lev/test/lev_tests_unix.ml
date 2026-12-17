open Stdune
open Printf
open Lev

let%expect_test "child" =
  let loop = Loop.default () in
  let stdin, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout = Unix.pipe ~cloexec:true () in
  let stderr_r, stderr = Unix.pipe ~cloexec:true () in
  Unix.close stdin_w;
  Unix.close stdout_r;
  Unix.close stderr_r;
  let stdin = Fd.unsafe_of_unix_file_descr stdin in
  let stdout = Fd.unsafe_of_unix_file_descr stdout in
  let stderr = Fd.unsafe_of_unix_file_descr stderr in
  let prog =
    Bin.which ~path:(Env_path.path Env.initial) "sh" |> Option.value_exn |> Path.to_string
  in
  let pid =
    let args = Array.Immutable.of_list [ "-c"; "exit 42" ] in
    Spawn.spawn ~nice:None ~prog ~argv0:"sh" ~args ~stdin ~stdout ~stderr () |> Pid.to_int
  in
  let child =
    match Child.create with
    | Error `Unimplemented -> assert false
    | Ok create ->
      create
        (fun t ~pid:pid' status ->
           Child.stop t loop;
           (match status with
            | Unix.WEXITED i -> printf "exited with status %d\n" i
            | _ -> assert false);
           assert (pid = pid'))
        (Pid pid)
        Terminate
  in
  Child.start child loop;
  Loop.run_until_done loop;
  [%expect {| exited with status 42 |}]
;;

let%expect_test "read from pipe" =
  let r, w = Unix.pipe () in
  Unix.set_nonblock r;
  Unix.set_nonblock w;
  let loop = Loop.create () in
  let io_r =
    Io.create
      (fun io fd events ->
         let b = Bytes.make 1 '0' in
         match Unix.read fd b 0 1 with
         | exception Unix.Unix_error (EAGAIN, _, _) -> ()
         | s ->
           assert (Io.Event.Set.mem events Read);
           assert (s = 1);
           printf "read char %s\n" (Bytes.to_string b);
           Unix.close r;
           Io.stop io loop)
      r
      (Io.Event.Set.create ~read:true ())
  in
  let io_w =
    Io.create
      (fun io fd events ->
         assert (Io.Event.Set.mem events Write);
         ignore (Unix.write fd (Bytes.make 1 'c') 0 1);
         print_endline "written to pipe";
         Unix.close w;
         Io.stop io loop)
      w
      (Io.Event.Set.create ~write:true ())
  in
  Io.start io_r loop;
  Io.start io_w loop;
  ignore (Loop.run_until_done loop);
  [%expect
    {|
    written to pipe
    read char c |}]
;;

let%expect_test "read when write end closed" =
  let r, w = Unix.pipe ~cloexec:true () in
  Unix.close w;
  Unix.set_nonblock r;
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let io_r =
    Io.create
      (fun io fd _events ->
         let b = Bytes.make 1 '0' in
         match Unix.read fd b 0 1 with
         | exception Unix.Unix_error (EAGAIN, _, _) -> assert false
         | 0 ->
           Lev.Io.stop io loop;
           print_endline "read 0 bytes"
         | _ -> assert false)
      r
      (Io.Event.Set.create ~read:true ())
  in
  Io.start io_r loop;
  Loop.run_until_done loop;
  [%expect
    {|
    read 0 bytes
  |}]
;;

let%expect_test "watch a closed fd" =
  let r, w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock r;
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let io_r =
    Io.create
      (fun io fd _events ->
         let b = Bytes.make 1 '0' in
         match Unix.read fd b 0 1 with
         | exception Unix.Unix_error (EBADF, _, _) ->
           print_endline "received EBADF";
           Io.stop io loop
         | _ -> assert false)
      r
      (Io.Event.Set.create ~read:true ())
  in
  Io.start io_r loop;
  let check =
    Check.create (fun check ->
      printf "closing after start\n";
      Unix.close w;
      Unix.close r;
      Check.stop check loop)
  in
  Check.start check loop;
  (* XXX why doesn't [run_until_done] work here? *)
  ignore (Loop.run loop Nowait);
  ignore (Loop.run loop Nowait);
  Loop.run_until_done loop;
  [%expect
    {|
    closing after start
    received EBADF
  |}]
;;

let%expect_test "closed fd revents only contain Read and Write bits" =
  let r, w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock r;
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let expected = Io.Event.Set.create ~read:true ~write:true () in
  let io_r =
    Io.create
      (fun io _fd events ->
         if Io.Event.Set.equal events expected
         then print_endline "events match Read | Write"
         else print_endline "BUG: unexpected bits in Io.Event.Set.t";
         Io.stop io loop)
      r
      (Io.Event.Set.create ~read:true ())
  in
  Io.start io_r loop;
  let check =
    Check.create (fun check ->
      Unix.close w;
      Unix.close r;
      Check.stop check loop)
  in
  Check.start check loop;
  ignore (Loop.run loop Nowait);
  ignore (Loop.run loop Nowait);
  Loop.run_until_done loop;
  [%expect {| events match Read | Write |}]
;;

let%expect_test "write to closed reader" =
  let r, w = Unix.pipe ~cloexec:true () in
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let old_sigpipe = Sys.signal Sys.sigpipe Sys.Signal_ignore in
  Unix.close r;
  let io =
    Io.create
      (fun io fd _ ->
         let bytes = Bytes.of_string "foobar" in
         match Unix.single_write fd bytes 0 (Bytes.length bytes) with
         | exception Unix.Unix_error (Unix.EPIPE, _, _) ->
           print_endline "received epipe";
           Io.stop io loop
         | _ -> assert false)
      w
      (Io.Event.Set.create ~write:true ())
  in
  Io.start io loop;
  Loop.run_until_done loop;
  Sys.set_signal Sys.sigpipe old_sigpipe;
  [%expect {| received epipe |}]
;;

let%expect_test "modify io watcher and preserve watched fd" =
  let left, right = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_nonblock left;
  Unix.set_nonblock right;
  let loop = Loop.create () in
  let io =
    Io.create
      (fun io fd events ->
         assert (fd = left);
         assert (Io.fd io = fd);
         assert (Io.Event.Set.mem events Write);
         print_endline "write";
         Io.stop io loop;
         Unix.close left;
         Unix.close right;
         Io.destroy io)
      left
      (Io.Event.Set.create ~read:true ())
  in
  let prepare =
    Prepare.create (fun prepare ->
      Io.stop io loop;
      Io.modify io (Io.Event.Set.create ~write:true ());
      Io.start io loop;
      Prepare.stop prepare loop;
      Prepare.destroy prepare)
  in
  Prepare.start prepare loop;
  Io.start io loop;
  Loop.run_until_done loop;
  [%expect {| write |}]
;;

let%expect_test "modify active io watcher is rejected" =
  let left, right = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_nonblock left;
  Unix.set_nonblock right;
  let loop = Loop.create () in
  let io = Io.create (fun _ _ _ -> ()) left (Io.Event.Set.create ~read:true ()) in
  Io.start io loop;
  ignore (Loop.run loop Nowait);
  (match Io.modify io (Io.Event.Set.create ~write:true ()) with
   | () -> print_endline "BUG: Io.modify succeeded while active"
   | exception Invalid_argument _ -> print_endline "rejected active Io.modify");
  Io.stop io loop;
  Io.destroy io;
  Loop.destroy loop;
  Unix.close left;
  Unix.close right;
  [%expect {| rejected active Io.modify |}]
;;

let%expect_test "stat watcher reports updated file metadata" =
  let path = Stdlib.Filename.temp_file "lev-stat" ".txt" in
  let oc = open_out_bin path in
  output_string oc "a";
  close_out oc;
  let loop = Loop.create () in
  let timer =
    Timer.create ~after:(Time.Span.of_secs 0.01) (fun timer ->
      let oc = open_out_gen [ Open_wronly; Open_append ] 0o666 path in
      output_string oc "bc";
      close_out oc;
      Timer.stop timer loop;
      Timer.destroy timer)
  in
  let watcher =
    match Stat.create with
    | Error `Unimplemented -> assert false
    | Ok create ->
      create ~path (fun watcher ->
        let stat = Stat.stat watcher in
        printf "size = %d\n" stat.Unix.st_size;
        Stat.stop watcher loop;
        Stat.destroy watcher)
  in
  Gc.minor ();
  Gc.full_major ();
  Stat.start watcher loop;
  Timer.start timer loop;
  Loop.run_until_done loop;
  Sys.remove path;
  [%expect {| size = 3 |}]
;;
