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
    try Fpath.link src' dst' with
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
      Path.mkdir_p (Path.parent_exn dst);
      Fpath.link src' dst'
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
  | () -> Ok
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> Already_present
  | exception e -> Error e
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
  match Optimistically.rename_noreplace ~src ~dst with
  | `Ok -> Ok
  | `Already_exists -> Already_present
  | exception e -> Error e
  | `Unsupported ->
    (match (mode : Mode.t) with
     | Hardlink ->
       (* The [src] comes from a fresh temporary file, so we should never get
          [EMLINK] *)
       link_atomically ~src ~dst
     | Copy ->
       (try
          if Fpath.exists (Path.to_string dst)
          then Already_present
          else (
            Optimistically.rename ~src ~dst;
            Ok)
        with
        | e -> Error e))
;;

let write_atomically ~mode ~content dst : Write_result.t =
  let perm = Permissions.Mode.create ~user:Permissions.read () in
  Temp.with_temp_file_fd
    ~perm
    ~dir:(Lazy.force Layout.temp_dir)
    ~prefix:"dune"
    ~suffix:"write"
    ~f:(function
      | Error e -> Write_result.Error e
      | Ok (temp_file, fd) ->
        let write_res = Io.write_fd fd content in
        let close_res = Result.try_with (fun () -> Fd.close fd) in
        (match write_res, close_res with
         | Error e, _ | Ok (), Error e -> Error e
         | Ok (), Ok () -> add_atomically ~mode ~src:temp_file ~dst))
    ()
;;
