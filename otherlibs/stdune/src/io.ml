let close_in = close_in

let close_out oc =
  match close_out oc with
  | () -> ()
  | exception exn ->
    let exn = Exn_with_backtrace.capture exn in
    close_out_noerr oc;
    Exn_with_backtrace.reraise exn
;;

let close_both (ic, oc) =
  Exn.try_all [ (fun () -> close_out oc); (fun () -> close_in ic) ]
;;

let input_lines =
  let rec loop ic acc =
    match input_line ic with
    | exception End_of_file -> List.rev acc
    | line -> loop ic (line :: acc)
  in
  fun ic -> loop ic []
;;

let input_zero_from_buffer from buf =
  match String.index_from_opt buf from '\x00' with
  | None -> None
  | Some eos -> Some (String.sub buf ~pos:from ~len:(eos - from), eos + 1)
;;

(* Note, the complexity of this function will be bad if the zero-separated
   elements are much larger than the current input buffer *)
let input_zero_separated =
  (* Take all the \0-terminated strings from [buf], return the scanned list and
     the remainder *)
  let rec scan_inputs_buf from buf acc =
    (* note that from is untouched if input_zero_from_buffer returns None *)
    match input_zero_from_buffer from buf with
    | Some (istr, from) -> scan_inputs_buf from buf (istr :: acc)
    | None ->
      let total_len = String.length buf in
      if total_len > from
      then (
        let rest = String.sub buf ~pos:from ~len:(total_len - from) in
        Some rest, acc)
      else None, acc
  in
  let ibuf_size = 65536 in
  let ibuf = Bytes.create ibuf_size in
  let rec input_loop ic rem acc =
    let res = input ic ibuf 0 ibuf_size in
    if res = 0
    then (
      (* end of file, check if there is a remainder, and return the results *)
      match rem with
      | Some rem -> List.rev (rem :: acc)
      | None -> List.rev acc)
    else (
      (* new input, append remainder and scan it *)
      let actual_input = Bytes.sub_string ibuf ~pos:0 ~len:res in
      let actual_input =
        match rem with
        | None -> actual_input
        | Some rem -> rem ^ actual_input
      in
      let rem, acc = scan_inputs_buf 0 actual_input acc in
      input_loop ic rem acc)
  in
  fun ic -> input_loop ic None []
;;

let compare_channels =
  let buf_len = 8192 in
  let mutex = Mutex0.create () in
  let global_bufs = ref None in
  let rec compare_bytes buf1 buf2 i1 i2 len =
    if len = 0
    then Ordering.Eq
    else (
      match Char.compare (Bytes.get buf1 i1) (Bytes.get buf2 i2) with
      | Eq -> compare_bytes buf1 buf2 (i1 + 1) (i2 + 1) (len - 1)
      | (Lt | Gt) as ord -> ord)
  in
  let rec loop buf1 buf2 ic1 ic2 pos1 len1 pos2 len2 =
    let pos1, len1 = if pos1 = len1 then 0, input ic1 buf1 0 buf_len else pos1, len1 in
    let pos2, len2 = if pos2 = len2 then 0, input ic2 buf2 0 buf_len else pos2, len2 in
    match len1 = 0, len2 = 0 with
    | true, true -> Ordering.Eq
    | true, false -> Lt
    | false, true -> Gt
    | false, false ->
      if pos1 = 0 && pos2 = 0 && len1 = buf_len && len2 = buf_len
      then (
        match Ordering.of_int (Bytes.compare buf1 buf2) with
        | Eq -> loop buf1 buf2 ic1 ic2 0 0 0 0
        | (Lt | Gt) as ord -> ord)
      else (
        let cmp_len = Int.min (len1 - pos1) (len2 - pos2) in
        match compare_bytes buf1 buf2 pos1 pos2 cmp_len with
        | Eq -> loop buf1 buf2 ic1 ic2 (pos1 + cmp_len) len1 (pos2 + cmp_len) len2
        | (Lt | Gt) as ord -> ord)
  in
  fun ic1 ic2 ->
    if Mutex0.try_lock mutex
    then
      Exn.protect
        ~f:(fun () ->
          let buf1, buf2 =
            match !global_bufs with
            | Some bufs -> bufs
            | None ->
              let bufs = Bytes.create buf_len, Bytes.create buf_len in
              global_bufs := Some bufs;
              bufs
          in
          loop buf1 buf2 ic1 ic2 0 0 0 0)
        ~finally:(fun () -> Mutex0.unlock mutex)
    else loop (Bytes.create buf_len) (Bytes.create buf_len) ic1 ic2 0 0 0 0
;;

let copy_channels =
  let buf_len = 65536 in
  let cached_buf = Atomic.make Bytes.empty in
  let rec loop buf ic oc =
    match input ic buf 0 buf_len with
    | 0 -> ()
    | n ->
      output oc buf 0 n;
      loop buf ic oc
  in
  fun ic oc ->
    let buf =
      let buf = Atomic.exchange cached_buf Bytes.empty in
      if Bytes.length buf = 0 then Bytes.create buf_len else buf
    in
    Exn.protect
      ~f:(fun () -> loop buf ic oc)
      ~finally:(fun () -> Atomic.set cached_buf buf)
;;

let setup_copy ~overwrite ?(chmod = Fun.id) ~src ~dst () =
  let ic = Stdlib.open_in_bin src in
  let oc =
    try
      let perm =
        (Unix.fstat (Unix.descr_of_in_channel ic)).st_perm
        |> Permissions.Mode.of_int
        |> chmod
        |> Permissions.Mode.to_int
      in
      let creation = if overwrite then Open_trunc else Open_excl in
      Stdlib.open_out_gen [ Open_wronly; Open_creat; creation; Open_binary ] perm dst
    with
    | exn ->
      close_in ic;
      Exn.reraise exn
  in
  ic, oc
;;

module Copyfile = struct
  (* Bindings to mac's fast copy function. It's similar to a hardlink, except
     it does COW when edited. It will also default back to regular copying if
     it fails for w/e reason *)
  external copyfile : string -> string -> bool -> unit = "stdune_copyfile"

  external sendfile
    :  src:Unix.file_descr
    -> dst:Unix.file_descr
    -> int
    -> unit
    = "stdune_sendfile"

  let available =
    match Platform.OS.value with
    | Darwin -> `Copyfile
    | Linux -> `Sendfile
    | _ -> `Nothing
  ;;

  let sendfile_with_fallback =
    let setup_copy ~overwrite ?(chmod = Fun.id) ~src ~dst () =
      match Unix.openfile src [ O_RDONLY; O_CLOEXEC ] 0 with
      | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Src_missing
      | exception exn -> Error (`Src_error (Exn_with_backtrace.capture exn))
      | fd_src ->
        let fd_src = Fd.unsafe_of_unix_file_descr fd_src in
        (match Unix.fstat (Fd.unsafe_to_unix_file_descr fd_src) with
         | exception exn ->
           let bt = Exn_with_backtrace.capture exn in
           Fd.close fd_src;
           Error (`Src_error bt)
         | src_stat ->
           (match src_stat.st_kind with
            | S_DIR ->
              Fd.close fd_src;
              Error `Src_is_a_dir
            | _ ->
              let open Result.O in
              let dst_perm =
                src_stat.st_perm
                |> Permissions.Mode.of_int
                |> chmod
                |> Permissions.Mode.to_int
              in
              let+ fd_dst, src_size =
                match
                  let creation = if overwrite then Unix.O_TRUNC else Unix.O_EXCL in
                  Unix.openfile dst [ O_WRONLY; O_CREAT; creation; O_CLOEXEC ] dst_perm
                with
                | fd_dst -> Ok (Fd.unsafe_of_unix_file_descr fd_dst, src_stat.st_size)
                | exception Unix.Unix_error (Unix.EISDIR, _, _) ->
                  Fd.close fd_src;
                  Error `Dst_is_a_dir
                | exception exn ->
                  let bt = Exn_with_backtrace.capture exn in
                  Fd.close fd_src;
                  Error (`Other bt)
              in
              fd_src, fd_dst, src_size, dst_perm))
    in
    fun ~overwrite ?chmod ~src ~dst () ->
      match setup_copy ~overwrite ?chmod ~src ~dst () with
      | Error _ as err -> err
      | Ok (src, dst, src_size, dst_perm) ->
        let close_fds () =
          Exn.try_all [ (fun () -> Fd.close src); (fun () -> Fd.close dst) ]
        in
        (match
           sendfile
             ~src:(Fd.unsafe_to_unix_file_descr src)
             ~dst:(Fd.unsafe_to_unix_file_descr dst)
             src_size;
           if overwrite then Unix.fchmod (Fd.unsafe_to_unix_file_descr dst) dst_perm
         with
         | exception Unix.Unix_error (EINVAL, "sendfile", _) ->
           (try
              Exn.protectx
                (Fd.to_in_channel src, Fd.to_out_channel dst)
                (* we make sure to close the fd's with the channel api to make
                   sure everything has been flushed *)
                ~f:(fun (ic, oc) ->
                  copy_channels ic oc;
                  if overwrite
                  then (
                    flush oc;
                    Unix.fchmod (Unix.descr_of_out_channel oc) dst_perm))
                ~finally:close_both;
              Ok ()
            with
            | exn -> Error (`Other (Exn_with_backtrace.capture exn)))
         | () ->
           close_fds ();
           Ok ()
         | exception exn ->
           let bt = Exn_with_backtrace.capture exn in
           close_fds ();
           Error (`Other bt))
  ;;

  let copyfile ~overwrite ?chmod ~src ~dst () =
    match Unix.stat src with
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Src_missing
    | exception exn -> Error (`Src_error (Exn_with_backtrace.capture exn))
    | { st_kind = S_DIR; _ } -> Error `Src_is_a_dir
    | src_stats ->
      (match copyfile src dst overwrite with
       | exception Unix.Unix_error (Unix.EPERM, "unlink", _) -> Error `Dst_is_a_dir
       | exception Unix.Unix_error (Unix.ENOENT, "realpath", _) -> Error `Src_missing
       | exception (Unix.Unix_error (_, "realpath", _) as exn) ->
         Error (`Src_error (Exn_with_backtrace.capture exn))
       | exception (Unix.Unix_error (Unix.EACCES, "copyfile", _) as exn) ->
         let bt = Exn_with_backtrace.capture exn in
         (match Unix.openfile src [ O_RDONLY; O_CLOEXEC ] 0 with
          | fd ->
            Unix.close fd;
            Error (`Other bt)
          | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Src_missing
          | exception src_exn -> Error (`Src_error (Exn_with_backtrace.capture src_exn)))
       | exception exn -> Error (`Other (Exn_with_backtrace.capture exn))
       | () ->
         (match chmod with
          | None -> Ok ()
          | Some chmod ->
            (match
               src_stats.st_perm
               |> Permissions.Mode.of_int
               |> chmod
               |> Permissions.Mode.to_int
               |> Unix.chmod dst
             with
             | () -> Ok ()
             | exception exn -> Error (`Other (Exn_with_backtrace.capture exn)))))
  ;;

  let copy_file_portable ~overwrite ?(chmod = Fun.id) ~src ~dst () =
    match Unix.openfile src [ O_RDONLY; O_CLOEXEC ] 0 with
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Src_missing
    | exception Unix.Unix_error (Unix.EISDIR, _, _) -> Error `Src_is_a_dir
    | exception exn ->
      let bt = Exn_with_backtrace.capture exn in
      if Stdlib.Sys.win32
      then (
        match Unix.stat src with
        | { st_kind = S_DIR; _ } -> Error `Src_is_a_dir
        | _ | (exception Unix.Unix_error _) -> Error (`Src_error bt))
      else Error (`Src_error bt)
    | fd_src ->
      (match Unix.fstat fd_src with
       | exception exn ->
         let bt = Exn_with_backtrace.capture exn in
         (try Unix.close fd_src with
          | Unix.Unix_error _ -> ());
         Error (`Src_error bt)
       | { st_kind = S_DIR; _ } ->
         (try Unix.close fd_src with
          | Unix.Unix_error _ -> ());
         Error `Src_is_a_dir
       | src_stat ->
         let ic = Unix.in_channel_of_descr fd_src in
         Stdlib.set_binary_mode_in ic true;
         let perm =
           src_stat.st_perm |> Permissions.Mode.of_int |> chmod |> Permissions.Mode.to_int
         in
         let creation = if overwrite then Unix.O_TRUNC else Unix.O_EXCL in
         (match Unix.openfile dst [ O_WRONLY; O_CREAT; creation; O_CLOEXEC ] perm with
          | exception Unix.Unix_error (Unix.EISDIR, _, _) ->
            close_in_noerr ic;
            Error `Dst_is_a_dir
          | exception (Unix.Unix_error (Unix.EEXIST, _, _) as exn) ->
            let bt = Exn_with_backtrace.capture exn in
            close_in_noerr ic;
            Error (`Other bt)
          | exception exn ->
            let bt = Exn_with_backtrace.capture exn in
            close_in_noerr ic;
            if Stdlib.Sys.win32
            then (
              match Unix.stat dst with
              | { st_kind = S_DIR; _ } -> Error `Dst_is_a_dir
              | _ | (exception Unix.Unix_error _) -> Error (`Other bt))
            else Error (`Other bt)
          | fd ->
            let oc = Unix.out_channel_of_descr fd in
            Stdlib.set_binary_mode_out oc true;
            (try
               Exn.protectx (ic, oc) ~finally:close_both ~f:(fun (ic, oc) ->
                 copy_channels ic oc;
                 if overwrite && not Sys.win32
                 then (
                   flush oc;
                   Unix.fchmod (Unix.descr_of_out_channel oc) perm));
               if overwrite && Sys.win32 then Unix.chmod dst perm;
               Ok ()
             with
             | exn -> Error (`Other (Exn_with_backtrace.capture exn)))))
  ;;

  let copy_file_best =
    match available with
    | `Sendfile -> sendfile_with_fallback
    | `Copyfile -> copyfile
    | `Nothing -> copy_file_portable
  ;;

  let copy_file_impl = ref `Best

  let copy_file ~overwrite ?chmod ~src ~dst () =
    match !copy_file_impl with
    | `Portable -> copy_file_portable ~overwrite ?chmod ~src ~dst ()
    | `Best -> copy_file_best ~overwrite ?chmod ~src ~dst ()
  ;;

  let copy_file_exn ~overwrite ?chmod ~src ~dst () =
    match copy_file ~overwrite ?chmod ~src ~dst () with
    | Ok () -> ()
    | Error `Src_missing ->
      raise (Sys_error (Printf.sprintf "%s: No such file or directory" src))
    | Error `Src_is_a_dir -> raise (Sys_error "Is a directory")
    | Error `Dst_is_a_dir -> raise (Sys_error (Printf.sprintf "%s: Is a directory" dst))
    | Error (`Src_error exn | `Other exn) -> Exn_with_backtrace.reraise exn
  ;;
end

let set_copy_impl m = Copyfile.copy_file_impl := m

let write_fd (fd : Fd.t) content =
  let start = Counter.Timer.start () in
  Counter.incr Metrics.File_write.count;
  Counter.add Metrics.File_write.bytes (String.length content);
  let res = Fs_io.write_fd (Fd.unsafe_to_unix_file_descr fd) content in
  Counter.Timer.stop Metrics.File_write.time start;
  res
;;

module Atomic_tmpfile = struct
  external has_o_tmpfile : unit -> bool = "stdune_has_o_tmpfile"
  external open_tmpfile : string -> int -> Unix.file_descr = "stdune_open_tmpfile"
  external link_fd : Unix.file_descr -> string -> unit = "stdune_link_fd"

  let available = lazy (has_o_tmpfile () && Fpath.exists "/proc/self/fd")

  let open_ ~perm ~dir =
    if not (Lazy.force available)
    then None
    else (
      match open_tmpfile dir (Permissions.Mode.to_int perm) with
      | fd -> Some (Fd.unsafe_of_unix_file_descr fd)
      | exception Unix.Unix_error ((EOPNOTSUPP | EISDIR | EINVAL), _, _) -> None)
  ;;

  let link_into_place fd ~dir ~dst =
    let raw_fd = Fd.unsafe_to_unix_file_descr fd in
    match link_fd raw_fd dst with
    | () -> ()
    | exception Unix.Unix_error (EEXIST, _, _) ->
      let temp_path =
        Temp.String_path.try_paths ~dir ~prefix:".#dune" ~suffix:"tmp" ~f:(fun path ->
          match link_fd raw_fd path with
          | () -> Ok path
          | exception Unix.Unix_error (EEXIST, _, _) -> Error `Retry)
      in
      (match Fpath.rename ~src:temp_path ~dst with
       | Ok () -> ()
       | Error err ->
         Fpath.unlink_no_err temp_path;
         Fpath.rename_error_to_unix_error ~src:temp_path err |> Unix_error.Detailed.raise)
  ;;
end

let with_named_atomic_temp_file ~perm ~dir path ~f =
  let temp_path, fd =
    Temp.String_path.temp_file_fd ~perm ~dir ~prefix:".#dune" ~suffix:"tmp" ()
  in
  match
    let res = f fd in
    Fpath.rename_exn temp_path path;
    res
  with
  | res -> res
  | exception exn ->
    Fpath.unlink_no_err temp_path;
    Exn.reraise exn
;;

let write_file_atomic ~perm ~path ~data =
  let dir = Filename.dirname path in
  match Atomic_tmpfile.open_ ~perm ~dir with
  | exception exn -> Error exn
  | Some fd ->
    let res =
      match Fs_io.write_fd (Fd.unsafe_to_unix_file_descr fd) data with
      | Error _ as err -> err
      | Ok () ->
        (match Atomic_tmpfile.link_into_place fd ~dir ~dst:path with
         | () -> Ok ()
         | exception exn -> Error exn)
    in
    Fd.close fd;
    res
  | None ->
    (match
       with_named_atomic_temp_file ~perm ~dir path ~f:(fun fd ->
         let res = Fs_io.write_fd (Fd.unsafe_to_unix_file_descr fd) data in
         Fd.close fd;
         match res with
         | Ok () -> ()
         | Error exn -> Exn.reraise exn)
     with
     | () -> Ok ()
     | exception exn -> Error exn)
;;

let with_file_out_atomic ~binary ~perm path ~f =
  let dir = Filename.dirname path in
  match Atomic_tmpfile.open_ ~perm ~dir with
  | Some fd ->
    let oc = Fd.to_out_channel fd in
    Stdlib.set_binary_mode_out oc binary;
    Exn.protectx oc ~finally:close_out ~f:(fun oc ->
      let res = f oc in
      flush oc;
      Atomic_tmpfile.link_into_place fd ~dir ~dst:path;
      res)
  | None ->
    with_named_atomic_temp_file ~perm ~dir path ~f:(fun fd ->
      let oc = Fd.to_out_channel fd in
      Stdlib.set_binary_mode_out oc binary;
      Exn.protectx oc ~finally:close_out ~f)
;;

module Make (Path : sig
    type t

    val to_string : t -> string
  end) =
struct
  type path = Path.t

  let open_in ?(binary = true) p =
    let fn = Path.to_string p in
    if binary then Stdlib.open_in_bin fn else Stdlib.open_in fn
  ;;

  let default_out_perm = Permissions.Mode.default_file

  let open_out ?(binary = true) ?(perm = default_out_perm) p =
    let fn = Path.to_string p in
    let flags : Stdlib.open_flag list =
      [ Open_wronly; Open_creat; Open_trunc; (if binary then Open_binary else Open_text) ]
    in
    Stdlib.open_out_gen flags (Permissions.Mode.to_int perm) fn
  ;;

  let is_dir path =
    match Unix.stat path with
    | { st_kind = S_DIR; _ } -> true
    | _ | (exception Unix.Unix_error _) -> false
  ;;

  let classify_read_error path exn =
    match Unix.stat path with
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Not_found
    | { st_kind = S_DIR; _ } -> Error `Is_a_dir
    | _ | (exception Unix.Unix_error _) -> Error (`Other exn)
  ;;

  let with_file_in ?binary fn ~f =
    match open_in ?binary fn with
    | exception exn -> classify_read_error (Path.to_string fn) exn
    | ic ->
      let res =
        match f ic with
        | res -> Ok res
        | exception (Sys_error _ as exn) ->
          if is_dir (Path.to_string fn) then Error `Is_a_dir else Error (`Other exn)
        | exception exn ->
          let bt = Exn_with_backtrace.capture exn in
          close_in_noerr ic;
          Exn_with_backtrace.reraise bt
      in
      close_in ic;
      res
  ;;

  let with_file_in_exn ?binary fn ~f =
    Exn.protectx (open_in ?binary fn) ~finally:close_in ~f
  ;;

  let with_file_out ?(binary = true) ?(perm = default_out_perm) ?(atomic = false) p ~f =
    if atomic
    then with_file_out_atomic ~binary ~perm (Path.to_string p) ~f
    else Exn.protectx (open_out ~binary ~perm p) ~finally:close_out ~f
  ;;

  let with_lexbuf_from_file fn ~f =
    with_file_in fn ~f:(fun ic ->
      let lb = Lexing.from_channel ic in
      lb.lex_curr_p
      <- { pos_fname = Path.to_string fn; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 };
      f lb)
  ;;

  let with_lexbuf_from_file_exn fn ~f =
    with_file_in_exn fn ~f:(fun ic ->
      let lb = Lexing.from_channel ic in
      lb.lex_curr_p
      <- { pos_fname = Path.to_string fn; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 };
      f lb)
  ;;

  let read_file_text fn =
    match with_file_in ~binary:false fn ~f:Fs_io.read_all_unless_large with
    | Ok (Ok s) -> Ok s
    | Ok (Error exn) -> Error (`Other exn)
    | Error _ as err -> err
  ;;

  let read_file ?(binary = true) fn =
    let start = Counter.Timer.start () in
    Counter.incr Metrics.File_read.count;
    let path = Path.to_string fn in
    let res =
      if binary
      then (
        match Fs_io.read_file path with
        | Ok s -> Ok s
        | Error (Unix.Unix_error (Unix.ENOENT, _, _)) -> Error `Not_found
        | Error (Unix.Unix_error (Unix.EISDIR, _, _)) -> Error `Is_a_dir
        | Error (Unix.Unix_error (Unix.EACCES, _, _)) when Stdlib.Sys.win32 && is_dir path
          -> Error `Is_a_dir
        | Error exn -> Error (`Other exn)
        | exception exn -> Error (`Other exn))
      else read_file_text fn
    in
    (match res with
     | Error _ -> ()
     | Ok contents -> Counter.add Metrics.File_read.bytes (String.length contents));
    Counter.Timer.stop Metrics.File_read.time start;
    res
  ;;

  let read_file_if_small fn ~max_size =
    let start = Counter.Timer.start () in
    Counter.incr Metrics.File_read.count;
    let res =
      try Fs_io.read_file_if_small (Path.to_string fn) ~max_size with
      | exn -> Error exn
    in
    (match res with
     | Ok (Some contents) -> Counter.add Metrics.File_read.bytes (String.length contents)
     | Ok None | Error _ -> ());
    Counter.Timer.stop Metrics.File_read.time start;
    res
  ;;

  let read_file_exn ?binary fn =
    match read_file ?binary fn with
    | Ok s -> s
    | Error `Not_found -> raise (Unix.Unix_error (Unix.ENOENT, "open", Path.to_string fn))
    | Error `Is_a_dir -> raise (Unix.Unix_error (Unix.EISDIR, "read", Path.to_string fn))
    | Error (`Other exn) -> raise exn
  ;;

  let lines_of_file fn = with_file_in fn ~f:input_lines ~binary:false

  let lines_of_file_exn fn =
    match lines_of_file fn with
    | Ok lines -> lines
    | Error `Not_found -> raise (Unix.Unix_error (Unix.ENOENT, "open", Path.to_string fn))
    | Error `Is_a_dir -> raise (Unix.Unix_error (Unix.EISDIR, "read", Path.to_string fn))
    | Error (`Other exn) -> raise exn
  ;;

  let zero_strings_of_file fn = with_file_in_exn fn ~f:input_zero_separated ~binary:true

  let classify_write_unix_error path = function
    | Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Not_found
    | Unix.Unix_error (Unix.EISDIR, _, _) -> Error `Is_a_dir
    | Unix.Unix_error ((Unix.EACCES | Unix.EEXIST), _, _)
      when Stdlib.Sys.win32 && is_dir path -> Error `Is_a_dir
    | exn -> Error (`Other exn)
  ;;

  let classify_write_error path exn =
    match exn with
    | Unix.Unix_error _ -> classify_write_unix_error path exn
    | _ ->
      if String.equal path ""
      then Error `Not_found
      else (
        match Unix.stat path with
        | { st_kind = S_DIR; _ } -> Error `Is_a_dir
        | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
          (match Unix.stat (Filename.dirname path) with
           | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Not_found
           | _ | (exception Unix.Unix_error _) -> Error (`Other exn))
        | _ | (exception Unix.Unix_error _) -> Error (`Other exn))
  ;;

  let write_file ?(binary = true) ?perm ?(atomic = false) fn data =
    let start = Counter.Timer.start () in
    Counter.incr Metrics.File_write.count;
    Counter.add Metrics.File_write.bytes (String.length data);
    let path = Path.to_string fn in
    let perm = Option.value ~default:default_out_perm perm in
    let res =
      if binary
      then (
        let res =
          if atomic
          then write_file_atomic ~perm ~path ~data
          else Fs_io.write_file ~perm:(Permissions.Mode.to_int perm) ~data ~path
        in
        match res with
        | Ok () -> Ok ()
        | Error exn -> classify_write_unix_error path exn)
      else (
        match
          with_file_out ~binary ~perm ~atomic fn ~f:(fun oc -> output_string oc data)
        with
        | () -> Ok ()
        | exception exn -> classify_write_error path exn)
    in
    Counter.Timer.stop Metrics.File_write.time start;
    res
  ;;

  let write_file_exn ?binary ?perm ?atomic fn data =
    match write_file ?binary ?perm ?atomic fn data with
    | Ok () -> ()
    | Error `Not_found -> raise (Unix.Unix_error (Unix.ENOENT, "open", Path.to_string fn))
    | Error `Is_a_dir -> raise (Unix.Unix_error (Unix.EISDIR, "open", Path.to_string fn))
    | Error (`Other exn) -> raise exn
  ;;

  let write_lines ?binary ?perm ?atomic fn lines =
    let start = Counter.Timer.start () in
    Counter.incr Metrics.File_write.count;
    let res =
      with_file_out ?binary ?perm ?atomic fn ~f:(fun oc ->
        List.iter
          ~f:(fun line ->
            Counter.add Metrics.File_write.bytes (String.length line + 1);
            output_string oc line;
            output_string oc "\n")
          lines)
    in
    Counter.Timer.stop Metrics.File_write.time start;
    res
  ;;

  let read_file_and_normalize_eols_exn fn =
    if not Stdlib.Sys.win32
    then read_file_exn fn
    else (
      let src = read_file_exn fn in
      let len = String.length src in
      let dst = Bytes.create len in
      let rec find_next_crnl i =
        match String.index_from src i '\r' with
        | None -> None
        | Some j ->
          if j + 1 < len && src.[j + 1] = '\n' then Some j else find_next_crnl (j + 1)
      in
      let rec loop src_pos dst_pos =
        match find_next_crnl src_pos with
        | None ->
          let len =
            if len > src_pos && src.[len - 1] = '\r'
            then len - 1 - src_pos
            else len - src_pos
          in
          Bytes.blit_string ~src ~src_pos ~dst ~dst_pos ~len;
          Bytes.sub_string dst ~pos:0 ~len:(dst_pos + len)
        | Some i ->
          let len = i - src_pos in
          Bytes.blit_string ~src ~src_pos ~dst ~dst_pos ~len;
          let dst_pos = dst_pos + len in
          Bytes.set dst dst_pos '\n';
          loop (i + 2) (dst_pos + 1)
      in
      loop 0 0)
  ;;

  let compare_files fn1 fn2 =
    with_file_in_exn ~binary:true fn1 ~f:(fun ic1 ->
      with_file_in_exn ~binary:true fn2 ~f:(fun ic2 -> compare_channels ic1 ic2))
  ;;

  let compare_text_files fn1 fn2 =
    if not Stdlib.Sys.win32
    then compare_files fn1 fn2
    else (
      let s1 = read_file_and_normalize_eols_exn fn1 in
      let s2 = read_file_and_normalize_eols_exn fn2 in
      String.compare s1 s2)
  ;;

  let setup_copy ?chmod ~src ~dst () =
    let src = Path.to_string src in
    let dst = Path.to_string dst in
    setup_copy ~overwrite:true ?chmod ~src ~dst ()
  ;;

  let copy_file ~overwrite ?chmod ~src ~dst () =
    let src = Path.to_string src in
    let dst = Path.to_string dst in
    match Copyfile.copy_file ~overwrite ?chmod ~src ~dst () with
    | (Ok () | Error (`Src_missing | `Src_is_a_dir | `Dst_is_a_dir)) as res -> res
    | Error (`Src_error { Exn_with_backtrace.exn; _ }) -> Error (`Src_error exn)
    | Error (`Other { Exn_with_backtrace.exn; _ }) -> Error (`Other exn)
  ;;

  let copy_file_exn ~overwrite ?chmod ~src ~dst () =
    let src = Path.to_string src in
    let dst = Path.to_string dst in
    Copyfile.copy_file_exn ~overwrite ?chmod ~src ~dst ()
  ;;

  let file_line path n =
    match
      with_file_in ~binary:false path ~f:(fun ic ->
        for _ = 1 to n - 1 do
          ignore (input_line ic)
        done;
        input_line ic)
    with
    | Ok _ as ok -> ok
    | Error (`Not_found | `Is_a_dir | `Other _) as err -> err
    | exception End_of_file -> Error `End_of_file
  ;;

  let file_lines path ~start ~stop =
    match
      with_file_in ~binary:true path ~f:(fun ic ->
        let rec aux acc lnum =
          if lnum > stop
          then List.rev acc
          else if lnum < start
          then (
            ignore (input_line ic);
            aux acc (lnum + 1))
          else (
            let line = input_line ic in
            aux ((string_of_int lnum, line) :: acc) (lnum + 1))
        in
        aux [] 1)
    with
    | Ok _ as ok -> ok
    | Error (`Not_found | `Is_a_dir | `Other _) as err -> err
    | exception End_of_file -> Error `End_of_file
  ;;

  let cat ?binary ?dst fn =
    let dst =
      match dst with
      | Some dst -> dst
      | None -> stdout
    in
    with_file_in_exn ?binary fn ~f:(fun ic -> copy_channels ic dst)
  ;;
end

include Make (Path)

module String_path = struct
  include Make (struct
      type t = string

      let to_string x = x
    end)
end

let portable_symlink ~overwrite ~src ~dst =
  if Stdlib.Sys.win32
  then copy_file_exn ~overwrite ~src ~dst ()
  else (
    let src =
      match Path.parent dst with
      | None -> Path.to_string src
      | Some from ->
        (* A relative symlink target is resolved from the real directory that
           contains [dst], not necessarily from the lexical spelling of [from].
           External paths may contain symlinked prefixes (for example
           /var -> /private/var on macOS), so keep external-to-external symlink
           targets absolute. *)
        (match Path.as_external src, Path.as_external from with
         | Some _, Some _ -> Path.to_string src
         | _ -> Path.reach ~from src)
    in
    let dst = Path.to_string dst in
    try Unix.symlink src dst with
    | Unix.Unix_error (Unix.EEXIST, _, _) as exn when overwrite ->
      (match Unix.readlink dst with
       | exception Unix.Unix_error _ -> raise exn
       | target when target = src -> ()
       | _ ->
         (* @@DRA Win32 remove read-only attribute needed when symlinking
            enabled *)
         Unix.unlink dst;
         Unix.symlink src dst))
;;

let portable_hardlink ~overwrite ~src ~dst =
  let user_error msg =
    User_error.raise
      [ Pp.textf
          "Sandbox creation error: cannot resolve symbolic link %S."
          (Path.to_string src)
      ; User_error.reason (Pp.verbatim msg)
      ]
  in
  let src =
    match Fpath.follow_symlink (Path.to_string src) with
    | Ok path -> Path.of_string path
    | Error Not_a_symlink -> src
    | Error Max_depth_exceeded ->
      user_error "Too many indirections; is this a cyclic symbolic link?"
    | Error (Unix_error error) -> user_error (Unix_error.Detailed.to_string_hum error)
  in
  let src_s = Path.to_string src in
  let dst_s = Path.to_string dst in
  let rec try_link ~allow_overwrite =
    match Fpath.link ~src:src_s ~dst:dst_s with
    | Ok () -> ()
    | Error `Already_exists when allow_overwrite ->
      (* CR-someday amokhov: Investigate why we need to occasionally clear the
          destination (we also do this in the symlink case above). Perhaps, the
          list of dependencies may have duplicates? If yes, it may be better to
          filter out the duplicates first. *)
      Fpath.unlink_exn dst_s;
      try_link ~allow_overwrite:false
    | Error (`Unsupported | `Too_many_links) ->
      (* If the file system does not support hard links (should not really
         happen in practice on Windows NTFS/ReFS), or if we reached the limit
         on the number of hard links per file (probably only for empty files),
         fall back to copying. *)
      copy_file_exn ~overwrite ~src ~dst ()
    | Error err ->
      Fpath.link_error_to_unix_error ~src:src_s err |> Unix_error.Detailed.raise
  in
  try_link ~allow_overwrite:overwrite
;;
