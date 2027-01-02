open Stdune

module Optimistically = struct
  let rename ~src ~dst =
    let src' = Path.to_string src in
    let dst' = Path.to_string dst in
    match Fpath.rename ~src:src' ~dst:dst' with
    | Ok () -> ()
    | Error `Not_found ->
      Path.mkdir_p (Path.parent_exn dst);
      Fpath.rename_exn src' dst'
    | Error err ->
      Fpath.rename_error_to_unix_error ~src:src' err |> Unix_error.Detailed.raise
  ;;

  let rename_noreplace ~src ~dst =
    let src' = Path.to_string src in
    let dst' = Path.to_string dst in
    try Fpath.rename_noreplace ~src:src' ~dst:dst' with
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
      Path.mkdir_p (Path.parent_exn dst);
      Fpath.rename_noreplace ~src:src' ~dst:dst'
  ;;

  let link ~src ~dst =
    let src' = Path.to_string src in
    let dst' = Path.to_string dst in
    match Fpath.link ~src:src' ~dst:dst' with
    | Ok () -> Ok ()
    | Error `Not_found ->
      Path.mkdir_p (Path.parent_exn dst);
      Fpath.link ~src:src' ~dst:dst'
    | Error _ as err -> err
  ;;
end

module Write_result = struct
  type t =
    | Ok
    | Already_present
    | Error of exn
end

let link_atomically ~src ~dst : Write_result.t =
  match Optimistically.link ~src ~dst with
  | Ok () -> Ok
  | Error `Already_exists -> Already_present
  | Error err ->
    let err, syscall, arg =
      Fpath.link_error_to_unix_error ~src:(Path.to_string src) err
    in
    Error (Unix.Unix_error (err, syscall, arg))
;;

(* A primitive for atomically adding entries to the cache.

   First attempts an atomic non-overwriting rename ([Fpath.rename_noreplace]),
   which moves [src] to [dst] in a single operation if [dst] does not exist.
   On platforms or filesystems where that is unsupported, falls back to:

   - [Hardlink]: Create a hard link [dst] pointing to [src], returning
     [Already_present] on [EEXIST].

   - [Copy]: Check [Fpath.exists] and rename [src] to [dst]. If [dst] is
     created between the check and the rename, [dst] will be silently
     overwritten. *)
let add_atomically ~mode ~src ~dst : Write_result.t =
  let src_s = Path.to_string src in
  match Optimistically.rename_noreplace ~src ~dst with
  | `Ok -> Ok
  | `Already_exists ->
    Fpath.unlink_no_err src_s;
    Already_present
  | exception e ->
    Fpath.unlink_no_err src_s;
    Error e
  | `Unsupported ->
    (match (mode : Mode.t) with
     | Hardlink ->
       (* The [src] comes from a fresh temporary file, so we should never get
          [EMLINK] *)
       let res = link_atomically ~src ~dst in
       Fpath.unlink_no_err src_s;
       res
     | Copy ->
       (try
          if Fpath.exists (Path.to_string dst)
          then (
            Fpath.unlink_no_err src_s;
            Already_present)
          else (
            Optimistically.rename ~src ~dst;
            Ok)
        with
        | e ->
          Fpath.unlink_no_err src_s;
          Error e))
;;

let write_atomically ~mode ~content dst : Write_result.t =
  let perm = Permissions.Mode.create ~user:Permissions.read () in
  let dir = Lazy.force Layout.temp_dir |> Path.to_string in
  let create () =
    Temp.String_path.temp_file_fd ~perm ~dir ~prefix:"dune" ~suffix:"write" ()
  in
  match
    match create () with
    | res -> Ok res
    | exception (Unix.Unix_error (Unix.ENOENT, _, _) as e) ->
      (match Fpath.mkdir_p dir with
       | `Created ->
         (match create () with
          | res -> Ok res
          | exception e -> Error e)
       | `Already_exists | (exception _) -> Error e)
    | exception e -> Error e
  with
  | Error e -> Error e
  | Ok (temp_file, fd) ->
    let write_res = Io.write_fd fd content in
    let close_res = Result.try_with (fun () -> Fd.close fd) in
    (match write_res, close_res with
     | Error e, _ | Ok (), Error e ->
       Fpath.unlink_no_err temp_file;
       Error e
     | Ok (), Ok () -> add_atomically ~mode ~src:(Path.of_string temp_file) ~dst)
;;
