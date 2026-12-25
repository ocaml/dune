open Import

module Trimming_result = struct
  type t =
    { trimmed_bytes : int64
    ; number_of_files_removed : int
    }

  let empty = { trimmed_bytes = 0L; number_of_files_removed = 0 }

  (* CR-someday amokhov: Right now Dune doesn't support large (>1Gb) files on
     32-bit platforms due to the pervasive use of [int] for representing
     individual file sizes. It's not fundamentally difficult to switch to
     [int64], so we should do it if it becomes a real issue. *)
  let add t ~(bytes : int) =
    { trimmed_bytes = Int64.add t.trimmed_bytes (Int64.of_int bytes)
    ; number_of_files_removed = t.number_of_files_removed + 1
    }
  ;;
end

let try_unlink path =
  match Fpath.unlink_exn (Path.to_string path) with
  | () -> true
  | exception Unix.Unix_error _ -> false
;;

let trim_broken_metadata_entries_for_layout (module L : Layout.Versioned) ~trimmed_so_far =
  List.fold_left
    Version.Metadata.all
    ~init:trimmed_so_far
    ~f:(fun trimmed_so_far version ->
      let file_path = L.file_path (Version.Metadata.file_version version) in
      L.list_metadata_entries version
      |> Seq.fold_left ~init:trimmed_so_far ~f:(fun trimmed_so_far path ->
        let should_be_removed =
          match Local.Artifacts.Metadata_file.load path with
          | Not_found_in_cache ->
            (* A concurrent process must have removed this metadata file. No
               need to try removing such "phantom" metadata files again. *)
            false
          | Error (Failure _) ->
            (* If a metadata file is malformed, let's trim it. *)
            true
          | Error _ ->
            (* Preserve metadata on transient or permission I/O errors (e.g.
               EACCES, EMFILE, EIO). *)
            false
          | Restored { entries } ->
            List.exists entries ~f:(function
              | { Local.Artifacts.Metadata_entry.digest = None; path = _ } ->
                (* no digest means it's a directory. *)
                false
              | { digest = Some file_digest; path = _ } ->
                let reference = file_path ~file_digest in
                (match Fpath.exists (Path.to_string reference) with
                 | exists -> not exists
                 | exception Unix.Unix_error _ -> false))
        in
        match should_be_removed with
        | false -> trimmed_so_far
        | true ->
          (match Path.stat path with
           | Error _ ->
             (* Alas, here we can't take any (non-zero) credit, since we don't
                know the size of the deleted file. *)
             trimmed_so_far
           | Ok stats ->
             if try_unlink path
             then Trimming_result.add trimmed_so_far ~bytes:stats.st_size
             else trimmed_so_far)))
;;

let trim_broken_metadata_entries ~trimmed_so_far =
  let trimmed_so_far =
    trim_broken_metadata_entries_for_layout (module Layout.Versioned) ~trimmed_so_far
  in
  trim_broken_metadata_entries_for_layout (module Layout.Legacy) ~trimmed_so_far
;;

let files_in_cache_for_all_supported_versions () =
  let legacy =
    Version.File.all |> List.to_seq |> Seq.concat_map ~f:Layout.Legacy.list_file_entries
  in
  let current =
    Version.File.all
    |> List.to_seq
    |> Seq.concat_map ~f:Layout.Versioned.list_file_entries
  in
  Seq.append current legacy
;;

(* We call a cached file "unused" if there are currently no hard links to it
   from build directories. Note that [st_nlink] can return 0 if the file has
   been removed since we scanned the tree -- in this case we do not want to
   claim that its removal is the result of cache trimming and we, therefore,
   skip it while trimming. *)
let file_exists_and_is_unused ~stats = stats.Unix.st_kind = S_REG && stats.st_nlink = 1

module Unused_file = struct
  type t =
    { path : Path.t
    ; size : int
    ; ctime : float
    }
end

let unused_files_in_cache () =
  files_in_cache_for_all_supported_versions ()
  |> Seq.filter_map ~f:(fun path ->
    match Path.stat path with
    | Error _ -> None
    | Ok stats ->
      if file_exists_and_is_unused ~stats
      then Some { Unused_file.path; size = stats.st_size; ctime = stats.st_ctime }
      else None)
;;

(* Dune uses [ctime] to prioritise entries for deletion. How does this work?

   - In the [Hardlink] mode, an entry becomes unused when it loses the last
     hard link that points to it from a build directory. When this happens, the
     entry's [ctime] is modified. This means that the trimmer will start deleting
     entries starting from the one that became unused first.

   - In the [Copy] mode, all entries have hard link count of 1, and so they all
     appear to be unused to the trimmer. However, copying an entry to the cache,
     as well as copying it from the cache to a build directory, both change the
     entry's [ctime]. This means that the trimmer will start deleting entries
     starting from the one that was least recently created or used. *)
let trim ~goal =
  let goal, files =
    match goal with
    | `By goal when goal <= 0L -> Some goal, []
    | `To size when size <= 0L -> None, unused_files_in_cache () |> List.of_seq
    | (`By _ | `To _) as goal ->
      let files, overhead =
        unused_files_in_cache ()
        |> Seq.fold_left ~init:([], 0L) ~f:(fun (files, total) (file : Unused_file.t) ->
          file :: files, Int64.add total (Int64.of_int file.size))
      in
      let goal =
        match goal with
        | `By goal -> goal
        | `To size -> Int64.sub overhead size
      in
      let files =
        (* An exact byte goal may leave zero-byte entries, so keep sorting unless
           the goal strictly exceeds the total unused size. *)
        if goal <= 0L
        then []
        else if goal > overhead
        then files
        else
          List.sort files ~compare:(fun (x : Unused_file.t) y ->
            Float.compare x.ctime y.ctime)
      in
      Some goal, files
  in
  let rec delete (trimmed_so_far : Trimming_result.t) files =
    match goal with
    | Some goal when trimmed_so_far.trimmed_bytes >= goal -> trimmed_so_far
    | _ ->
      (match files with
       | [] -> trimmed_so_far
       | { Unused_file.path; size = _; ctime } :: rest ->
         let trimmed_so_far =
           match Path.stat path with
           | Error _ -> trimmed_so_far
           | Ok stats ->
             if
               file_exists_and_is_unused ~stats
               && (match Float.compare stats.st_ctime ctime with
                   | Lt | Eq -> true
                   | Gt -> false)
               && try_unlink path
             then
               (* CR-someday amokhov: We should really be using block_size * #blocks
                  because that's how much we save actually. *)
               Trimming_result.add trimmed_so_far ~bytes:stats.st_size
             else trimmed_so_far
         in
         delete trimmed_so_far rest)
  in
  let trimmed_so_far = delete Trimming_result.empty files in
  trim_broken_metadata_entries ~trimmed_so_far
;;

let overhead_size () =
  unused_files_in_cache ()
  |> Seq.fold_left ~init:0L ~f:(fun total file ->
    Int64.add total (Int64.of_int file.Unused_file.size))
;;

let clear () =
  let rm_rf path = Path.rm_rf ~allow_external:true path in
  let rmdir path =
    try Unix.rmdir (Path.to_string path) with
    | Unix.Unix_error ((ENOENT | ENOTEMPTY), _, _) -> ()
  in
  let rm_rf_all versions dir =
    List.iter versions ~f:(fun version ->
      let dir = Lazy.force (dir version) in
      rm_rf dir;
      Option.iter ~f:rmdir (Path.parent dir))
  in
  rm_rf_all Version.Metadata.all Layout.Versioned.metadata_storage_dir;
  rm_rf_all Version.File.all Layout.Versioned.file_storage_dir;
  rm_rf (Lazy.force Layout.temp_dir);
  rm_rf (Path.relative (Lazy.force Layout.legacy_cache_dir) "meta");
  rm_rf (Path.relative (Lazy.force Layout.legacy_cache_dir) "files");
  (* Do not catch errors when deleting the root directory so that they are
     reported to the user. *)
  let build_cache_dir = Path.to_string (Lazy.force Layout.build_cache_dir) in
  match Unix.rmdir build_cache_dir with
  | () -> ()
  | exception Unix.Unix_error (ENOENT, _, _) -> ()
;;
