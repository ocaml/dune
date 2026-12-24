open Stdune

external openpty
  :  int
  -> int
  -> Unix.file_descr * Unix.file_descr
  = "dune_monitor_openpty"

external set_winsize : Unix.file_descr -> int -> int -> unit = "dune_monitor_set_winsize"
external set_ctty : Unix.file_descr -> unit = "dune_monitor_set_ctty"

let find_sub ~sub s =
  let sub_len = String.length sub in
  let len = String.length s in
  if sub_len = 0
  then Some 0
  else if sub_len > len
  then None
  else (
    let rec loop i =
      if i > len - sub_len
      then None
      else if String.equal (String.sub s ~pos:i ~len:sub_len) sub
      then Some i
      else loop (i + 1)
    in
    loop 0)
;;

let count_sub ~sub s =
  let rec loop count s =
    match find_sub ~sub s with
    | None -> count
    | Some i -> loop (count + 1) (String.drop s (i + String.length sub))
  in
  loop 0 s
;;

let read_chunk master =
  let buf = Bytes.create 65536 in
  let rec loop () =
    match Unix.read master buf 0 (Bytes.length buf) with
    | n -> Bytes.sub_string buf ~pos:0 ~len:n
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
    | exception Unix.Unix_error (Unix.EIO, _, _) -> ""
  in
  loop ()
;;

let rec read_until_idle master ~idle =
  match Unix.select [ master ] [] [] idle with
  | [], _, _ -> ""
  | _ :: _, _, _ ->
    let data = read_chunk master in
    data ^ read_until_idle master ~idle
;;

let wait_sequence master pending seq =
  let rec loop () =
    match find_sub ~sub:seq !pending with
    | Some idx ->
      let after = idx + String.length seq in
      pending := String.sub !pending ~pos:after ~len:(String.length !pending - after)
    | None ->
      let data = read_chunk master in
      if String.is_empty data then failwith "terminal closed before its next checkpoint";
      pending := !pending ^ data;
      loop ()
  in
  loop ()
;;

let wait_build_result master pending target =
  let success = "Build succeeded: " ^ target ^ "." in
  let failure = "Build failed (1 error(s)): " ^ target ^ "." in
  let rec loop () =
    match
      List.find [ success; failure ] ~f:(fun result ->
        Option.is_some (find_sub ~sub:result !pending))
    with
    | Some result -> result
    | None ->
      let data = read_chunk master in
      if String.is_empty data then failwith "terminal closed before the build result";
      pending := !pending ^ data;
      loop ()
  in
  loop ()
;;

let drain_remaining master pending =
  let rec loop () =
    match Unix.select [ master ] [] [] 0.05 with
    | [], _, _ -> ()
    | _ :: _, _, _ ->
      let data = read_chunk master in
      if not (String.is_empty data)
      then (
        pending := !pending ^ data;
        loop ())
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ();
  let out = !pending in
  pending := "";
  out
;;

(* Return everything printed up to the end of the frame showing [target]. *)
let wait_output master pending target =
  let rec loop acc =
    let acc = acc ^ drain_remaining master pending in
    if Option.is_some (find_sub ~sub:target acc)
    then acc
    else (
      let data = read_chunk master in
      if String.is_empty data then failwith "terminal closed before its next checkpoint";
      loop (acc ^ data))
  in
  loop ""
;;

let rec waitpid_retry flags pid =
  match Unix.waitpid flags pid with
  | res -> res
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_retry flags pid
;;

(* Drain the PTY master while waiting so the child cannot deadlock writing to a
   small OS PTY buffer (e.g. 1024 bytes on macOS) before stopping or exiting. *)
let wait_draining master pending flags pid =
  let rec loop () =
    match waitpid_retry (Unix.WNOHANG :: flags) pid with
    | 0, _ ->
      (match Unix.select [ master ] [] [] 0.02 with
       | [], _, _ -> loop ()
       | _ :: _, _, _ ->
         let data = read_chunk master in
         if String.is_empty data
         then waitpid_retry flags pid
         else (
           pending := !pending ^ data;
           loop ())
       | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ())
    | res -> res
  in
  loop ()
;;

let is_raw fd = not (Unix.tcgetattr fd).Unix.c_icanon
let termios_equal (a : Unix.terminal_io) (b : Unix.terminal_io) = Poly.equal a b

let exit_code = function
  | Unix.WEXITED n -> n
  | Unix.WSIGNALED s -> 128 + abs s
  | Unix.WSTOPPED s -> 128 + abs s
;;

let stopped_with_sigstop = function
  | Unix.WSTOPPED s -> Int.equal s Sys.sigstop
  | Unix.WEXITED _ | Unix.WSIGNALED _ -> false
;;

let write_all fd s =
  let len = String.length s in
  let rec loop off =
    if off < len
    then (
      let n = Unix.write_substring fd s off (len - off) in
      loop (off + n))
  in
  loop 0
;;

let open_build_prompt master pending =
  wait_sequence master pending "[1] Diagnostics";
  write_all master "b";
  wait_sequence master pending " @install ";
  ignore (drain_remaining master pending : string)
;;

let () =
  let mode =
    match Sys.argv with
    | [| _; "burst" |] -> `Burst
    | [| _; "suspend-resume" |] -> `Suspend_resume
    | [| _; "synchronized-output" |] -> `Synchronized_output
    | [| _; "sigterm-while-stopped" |] -> `Sigterm_while_stopped
    | [| _; "unchanged-rows" |] -> `Unchanged_rows
    | [| _; "build-install-selected" |] -> `Build `Install_preset
    | [| _; "build-install-typed" |] -> `Build (`Typed "@install")
    | [| _; "build-target"; target |] -> `Build (`Typed target)
    | [| _; "resize" |] -> `Resize
    | _ -> failwith "usage: pty_driver.exe MODE [TARGET]"
  in
  let executable =
    match Bin.which ~path:(Env_path.path Env.initial) "dune-monitor" with
    | Some p -> Path.to_string p
    | None -> failwith "dune-monitor not found on PATH"
  in
  (* Keep the session leader alive through the shutdown checks: macOS revokes
     the controlling terminal when it exits. Fork first so [setsid] also works
     when the driver was started as a process group leader. *)
  (match Unix.fork () with
   | 0 -> ()
   | pid ->
     let _, status = waitpid_retry [] pid in
     Unix._exit (exit_code status));
  ignore (Unix.setsid ());
  let master, slave = openpty 24 80 in
  set_ctty slave;
  let original = Unix.tcgetattr slave in
  let child_env =
    Env.initial
    |> Env.add ~var:(Env.Var.of_string "TERM") ~value:"xterm-256color"
    |> Env.remove ~var:(Env.Var.of_string "INSIDE_EMACS")
    |> Env.to_unix
    |> Array.of_list
  in
  let pid = Unix.fork () in
  if pid = 0
  then (
    try
      Unix.close master;
      Unix.dup2 slave Unix.stdin;
      Unix.dup2 slave Unix.stdout;
      Unix.dup2 slave Unix.stderr;
      Unix.close slave;
      ignore (Unix.sigprocmask Unix.SIG_SETMASK []);
      Unix.execve executable [| executable; "--root"; "." |] child_env
    with
    | _ -> Unix._exit 127);
  ignore (Unix.sigprocmask Unix.SIG_SETMASK []);
  Sys.set_signal
    Sys.sigalrm
    (Sys.Signal_handle
       (fun _ -> failwith "terminal lifecycle did not reach its next checkpoint"));
  ignore (Unix.alarm 20);
  let pending = ref "" in
  let reaped = ref false in
  Fun.protect
    ~finally:(fun () ->
      ignore (Unix.alarm 0);
      if not !reaped
      then (
        (try Unix.kill pid Sys.sigkill with
         | Unix.Unix_error (Unix.ESRCH, _, _) -> ());
        ignore (waitpid_retry [] pid));
      (* Closing the master sends SIGHUP to our own foreground process group. *)
      Sys.set_signal Sys.sighup Sys.Signal_ignore;
      Unix.close master;
      Unix.close slave)
    (fun () ->
       wait_sequence master pending "\x1b[?1049h";
       Printf.printf "initial terminal mode is raw: %b\n%!" (is_raw slave);
       let terminate () =
         Unix.kill pid Sys.sigterm;
         let _, status = wait_draining master pending [] pid in
         reaped := true;
         Printf.printf "exit status: %d\n%!" (exit_code status)
       in
       match mode with
       | `Burst ->
         open_build_prompt master pending;
         let start = Unix.gettimeofday () in
         (* Keep reading, as a full PTY buffer would slow the monitor down. *)
         let output =
           List.init 200 ~f:(fun _ ->
             write_all master "x";
             read_until_idle master ~idle:0.002)
           |> String.concat ~sep:""
         in
         let output = output ^ read_until_idle master ~idle:0.05 in
         let elapsed = Unix.gettimeofday () -. start in
         (* Every frame draws the prompt being typed into. *)
         let frames = count_sub ~sub:"Target(s): " output in
         Printf.printf
           "burst of updates stays within 30 frames per second: %b\n%!"
           (frames > 0 && float_of_int frames <= (30. *. elapsed) +. 2.);
         terminate ()
       | `Suspend_resume ->
         for cycle = 1 to 2 do
           Unix.kill pid Sys.sigtstp;
           let _, status = wait_draining master pending [ Unix.WUNTRACED ] pid in
           Printf.printf
             "cycle %d suspended with SIGSTOP: %b\n%!"
             cycle
             (stopped_with_sigstop status);
           wait_sequence master pending "\x1b[?1049l";
           Printf.printf
             "cycle %d suspension restores terminal: %b\n%!"
             cycle
             (termios_equal (Unix.tcgetattr slave) original);
           Unix.kill pid Sys.sigcont;
           wait_sequence master pending "\x1b[?1049h";
           Printf.printf
             "cycle %d resumption restores raw mode: %b\n%!"
             cycle
             (is_raw slave)
         done;
         write_all master "q";
         let _, status = wait_draining master pending [] pid in
         reaped := true;
         Printf.printf "quit after resume: true\n%!";
         wait_sequence master pending "\x1b[?1049l";
         Printf.printf "exit status: %d\n%!" (exit_code status);
         Printf.printf
           "shutdown restores terminal: %b\n%!"
           (termios_equal (Unix.tcgetattr slave) original)
       | `Synchronized_output ->
         open_build_prompt master pending;
         write_all master "typed-target";
         let output = wait_output master pending "typed-target" in
         Printf.printf
           "frames use synchronized output: %b\n%!"
           (Option.is_some (find_sub ~sub:"\x1b[?2026h" output)
            && Option.is_some (find_sub ~sub:"\x1b[?2026l" output));
         terminate ()
       | `Build input ->
         let target =
           match input with
           | `Install_preset -> "@install"
           | `Typed target -> target
         in
         wait_sequence master pending "Initializing...";
         write_all master "b";
         wait_sequence master pending " @install ";
         Printf.printf "monitor offers @install: true\n%!";
         write_all
           master
           (match input with
            | `Install_preset -> "\x1b[A\r"
            | `Typed target -> target ^ "\r");
         let result = wait_build_result master pending target in
         Printf.printf "%s\n%!" result;
         write_all master "q";
         let _, status = wait_draining master pending [] pid in
         reaped := true;
         Printf.printf "monitor exit status: %d\n%!" (exit_code status)
       | `Unchanged_rows ->
         open_build_prompt master pending;
         write_all master "typed-target";
         let output = wait_output master pending "typed-target" in
         Printf.printf
           "typing repaints unchanged rows: %b\n%!"
           (Option.is_some (find_sub ~sub:" @install " output));
         terminate ()
       | `Sigterm_while_stopped ->
         Unix.kill pid Sys.sigtstp;
         let _, status = wait_draining master pending [ Unix.WUNTRACED ] pid in
         Printf.printf "suspended with SIGSTOP: %b\n%!" (stopped_with_sigstop status);
         wait_sequence master pending "\x1b[?1049l";
         Printf.printf
           "suspension restores terminal: %b\n%!"
           (termios_equal (Unix.tcgetattr slave) original);
         Unix.kill pid Sys.sigterm;
         Unix.kill pid Sys.sigcont;
         let _, status = wait_draining master pending [] pid in
         reaped := true;
         let tail = drain_remaining master pending in
         Printf.printf "exit status: %d\n%!" (exit_code status);
         Printf.printf
           "shutdown restores terminal: %b\n%!"
           (termios_equal (Unix.tcgetattr slave) original);
         Printf.printf
           "reentered alt-screen after SIGTERM: %b\n%!"
           (Option.is_some (find_sub ~sub:"\x1b[?1049h" tail))
       | `Resize ->
         open_build_prompt master pending;
         (* One more line leaves the existing rows where they are. *)
         set_winsize slave 25 80;
         ignore (wait_output master pending " @install " : string);
         Printf.printf "resizing repaints unchanged rows: true\n%!";
         terminate ())
;;
