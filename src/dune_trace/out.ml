open Stdune

type runtime_clock =
  { dune : Time.t
  ; runtime : int64
  }

type runtime =
  { callbacks : Runtime.Callbacks.t
  ; cursor : Runtime.cursor
  }

type writer =
  { fd : Fd.t
  ; buf : Buffer.t
  ; mutex : Mutex.t
  }

type t =
  { writer : writer
  ; cats : Category.Set.t
  ; alloc : Alloc.t option
  ; runtime : runtime option
  }

let fd t = t.writer.fd
let cats t = t.cats
let alloc t = t.alloc

(* CR-someday rgrinberg: remove this once we drop support for < 5.2 *)
external write_bigstring
  :  Unix.file_descr
  -> Bigstringaf.t
  -> int
  -> int
  -> int
  = "dune_trace_write"

let flush_unlocked =
  (* This loop will almost always result in a single write, but we make sure to
     write everything (albeit inefficiently) if the user is running out of disk
     space, is on NFS, or some exotic operation system that doesn't give us
     atomic writes with [O_APPEND] *)
  let rec loop (w : writer) pos len =
    if len = 0
    then Buffer.clear w.buf
    else (
      match
        write_bigstring
          (Fd.unsafe_to_unix_file_descr w.fd)
          (Buffer.buf w.buf)
          pos
          (Buffer.pos w.buf - pos)
      with
      | n -> loop w (pos + n) (len - n)
      | exception e ->
        let () =
          (* inefficient, but we just want to make sure we're preserving the
             invariants of [t] even if we fail for some odd reason. *)
          Buffer.drop w.buf pos
        in
        raise e)
  in
  fun w -> loop w 0 (Buffer.pos w.buf)
;;

let close t =
  let w = t.writer in
  Mutex.protect w.mutex (fun () ->
    if not (Fd.is_closed w.fd)
    then (
      flush_unlocked w;
      Fd.close w.fd))
;;

let to_buffer (w : writer) sexp =
  let rec loop = function
    | Csexp.Atom str ->
      Buffer.add_string w.buf (string_of_int (String.length str));
      Buffer.add_char w.buf ':';
      Buffer.add_string w.buf str
    | List e ->
      Buffer.add_char w.buf '(';
      List.iter ~f:loop e;
      Buffer.add_char w.buf ')'
  in
  loop sexp
;;

let emit_buffered (w : writer) event =
  let needed = Csexp.serialised_length event in
  if Buffer.available w.buf < needed
  then (
    let new_size = max (Buffer.pos w.buf + needed) (2 * Buffer.max_size w.buf) in
    Buffer.resize w.buf new_size);
  to_buffer w event
;;

let emit_writer ?(buffered = false) (w : writer) event =
  Mutex.protect w.mutex (fun () ->
    if not (Fd.is_closed w.fd)
    then (
      emit_buffered w event;
      if not buffered then flush_unlocked w))
;;

let emit ?buffered t event = emit_writer ?buffered t.writer event

let flush t =
  let w = t.writer in
  Mutex.protect w.mutex (fun () -> if not (Fd.is_closed w.fd) then flush_unlocked w)
;;

let emit_runtime t =
  Option.iter t.runtime ~f:(fun { callbacks; cursor } ->
    (* Avoid recording allocations done while consuming runtime events. *)
    Runtime.pause ();
    Exn.protect ~finally:Runtime.resume ~f:(fun () ->
      ignore (Runtime.read_poll cursor callbacks None);
      flush t))
;;

let start t k : Event.Async.t option =
  match t with
  | None -> None
  | Some _ ->
    let event_data = k () in
    let start = Time.now () in
    Some (Event.Async.create ~event_data ~start)
;;

let finish t event =
  match event with
  | None -> ()
  | Some { Event.Async.start; event_data = { args; cat; name } } ->
    let dur =
      let stop = Time.now () in
      Time.diff stop start
    in
    let event = Event.Event.complete ?args ~start ~dur cat ~name in
    emit t event
;;

let setup_runtime ~events_dir =
  Option.iter events_dir ~f:(fun path ->
    let dir = Path.relative (Path.parent_exn path) ".runtime-events" in
    Path.mkdir_p dir;
    Unix.putenv "OCAML_RUNTIME_EVENTS_DIR" (Path.to_absolute_filename dir));
  Runtime.start ();
  Runtime.pause ()
;;

let runtime_callbacks =
  (* Runtime event timestamps use the runtime's clock rather than the wall-clock
    timestamps used by dune trace. Keep one sample from both clocks to translate
    runtime timestamps into the trace clock. *)
  let runtime_clock_base clock timestamp =
    match !clock with
    | Some base -> base
    | None ->
      let runtime =
        match Runtime.current_timestamp () with
        | None -> timestamp
        | Some now -> Runtime.Timestamp.to_int64 now
      in
      let base = { dune = Time.now (); runtime } in
      clock := Some base;
      base
  in
  let time_of_runtime_timestamp clock timestamp =
    let timestamp = Runtime.Timestamp.to_int64 timestamp in
    let { dune; runtime } = runtime_clock_base clock timestamp in
    let delta = Int64.sub timestamp runtime |> Int64.to_int |> Time.Span.of_ns in
    Time.add dune delta
  in
  fun writer ->
    let clock = ref None in
    let emit event = emit_writer writer ~buffered:true event in
    let time timestamp = time_of_runtime_timestamp clock timestamp in
    Runtime.Callbacks.create
      ~runtime_begin:(fun ring_id timestamp phase ->
        emit (Event.runtime ring_id (time timestamp) `Begin phase))
      ~runtime_end:(fun ring_id timestamp phase ->
        emit (Event.runtime ring_id (time timestamp) `End phase))
      ~runtime_counter:(fun ring_id timestamp name value ->
        emit (Event.runtime_counter ring_id (time timestamp) name value))
      ()
;;

let trace_perm =
  Permissions.Mode.create
    ~user:Permissions.(read + write)
    ~group:Permissions.read
    ~other:Permissions.read
    ()
;;

let open_atomic target =
  let dir = Filename.dirname target in
  let tmp_path, fd =
    Temp.String_path.temp_file_fd
      ~perm:trace_perm
      ~append:true
      ~dir
      ~prefix:".#dune-trace"
      ~suffix:"tmp"
      ()
  in
  match Fpath.rename ~src:tmp_path ~dst:target with
  | Ok () -> fd
  | Error err ->
    Fpath.unlink_no_err tmp_path;
    Fd.close fd;
    Fpath.rename_error_to_unix_error ~src:tmp_path err |> Unix_error.Detailed.raise
;;

let open_path path =
  let target = Path.to_string path in
  if Sys.win32
  then
    Unix.openfile
      target
      [ O_TRUNC; O_APPEND; O_CLOEXEC; O_WRONLY; O_CREAT ]
      (Permissions.Mode.to_int trace_perm)
    |> Fd.unsafe_of_unix_file_descr
  else open_atomic target
;;

let create how =
  let cats = Category.enabled () in
  let runtime_enabled = Category.Set.mem cats Runtime in
  if runtime_enabled
  then
    setup_runtime
      ~events_dir:
        (match how with
         | `Fd _ -> None
         | `Path path -> Some path);
  let fd =
    match how with
    | `Fd fd -> fd
    | `Path path -> open_path path
  in
  let writer = { fd; buf = Buffer.create (1 lsl 16); mutex = Mutex.create () } in
  let alloc = if Category.Set.mem cats Alloc then Some (Alloc.start ()) else None in
  let runtime =
    match runtime_enabled with
    | false -> None
    | true ->
      let callbacks = runtime_callbacks writer in
      Some { callbacks; cursor = Runtime.create_cursor None }
  in
  let t = { writer; cats; alloc; runtime } in
  if runtime_enabled then Runtime.resume ();
  t
;;

let%test_module "writer" =
  (module struct
    let emit trace ~buffered =
      match emit ~buffered trace (Event.spawn_thread ~name:"test") with
      | () -> print_endline "ok"
      | exception Unix.Unix_error (error, _, _) ->
        printfn "error: %s" (Unix.error_message error)
    ;;

    let close trace =
      match close trace with
      | () -> print_endline "closed"
      | exception Unix.Unix_error (error, _, _) ->
        printfn "close error: %s" (Unix.error_message error)
    ;;

    let trace_on_reader () =
      let read, write = Unix.pipe () in
      Unix.close write;
      let fd = Fd.unsafe_of_unix_file_descr read in
      read, fd, create (`Fd fd)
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
      let trace = create (`Fd fd) in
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
            let trace1 = create (`Path path) in
            emit trace1 ~buffered:false;
            close trace1;
            let reader_fd = Unix.openfile path_str [ O_RDONLY ] 0 in
            Exn.protect
              ~finally:(fun () -> Unix.close reader_fd)
              ~f:(fun () ->
                let { Unix.st_dev = dev1; st_ino = ino1; _ } = Unix.fstat reader_fd in
                let trace2 = create (`Path path) in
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
  end)
;;
