open Fiber.O
module Shared_cache_config = Config
module Store_result = Local.Store_result
module Restore_result = Local.Restore_result
module Digest_result = Dune_digest.Digest_result
module Artifacts = Local.Artifacts

let config = ref Config.Disabled

open Import

module Store_artifacts_result = struct
  type t =
    | Stored of Digest.t Targets.Produced.t
    | Already_present of Digest.t Targets.Produced.t
    | Error of exn * Digest.t Targets.Produced.t option
    | Will_not_store_due_to_non_determinism of Digest.t Targets.Produced.t * Sexp.t

  let of_store_result ~artifacts t =
    match (t : Store_result.t) with
    | Stored -> Stored artifacts
    | Already_present -> Already_present artifacts
    | Error exn -> Error (exn, Some artifacts)
    | Will_not_store_due_to_non_determinism details ->
      Will_not_store_due_to_non_determinism (artifacts, details)
  ;;
end

module Miss_reason = struct
  type t =
    | Cache_disabled
    | Cannot_go_in_shared_cache
    | Rerunning_for_reproducibility_check
    | Not_found_in_cache
    | Error of string

  let to_string = function
    | Cache_disabled -> "cache disabled"
    | Cannot_go_in_shared_cache -> "can't go in shared cache"
    | Error exn -> sprintf "error: %s" exn
    | Rerunning_for_reproducibility_check -> "rerunning for reproducibility check"
    | Not_found_in_cache -> "not found in cache"
  ;;
end

let remove_write_permissions perm =
  perm
  |> Permissions.Mode.of_int
  |> Permissions.remove Permissions.write
  |> Permissions.Mode.to_int
;;

let prepare_file path =
  let path = Path.Build.to_string path in
  match Unix.lstat path with
  | { Unix.st_kind = Unix.S_REG; st_perm; _ } ->
    let perm = remove_write_permissions st_perm in
    let chmod_ok =
      if perm = st_perm
      then true
      else (
        match Unix.chmod path perm with
        | () -> true
        | exception Unix.Unix_error _ -> false)
    in
    if chmod_ok
    then Some (Permissions.test Permissions.execute (Permissions.Mode.of_int st_perm))
    else None
  | (exception Unix.Unix_error _) | _ -> None
;;

let prepare_dir path =
  let path = Path.Build.to_string path in
  match Unix.lstat path with
  | { Unix.st_kind = Unix.S_DIR; st_perm; _ } ->
    let mode = Permissions.Mode.of_int st_perm in
    (* Adding "executable" permissions to directories mean we can traverse them. *)
    if Permissions.test Permissions.execute mode
    then true
    else (
      match
        Unix.chmod
          path
          (Permissions.add Permissions.execute mode |> Permissions.Mode.to_int)
      with
      | () -> true
      | exception Unix.Unix_error _ -> false)
  | (exception Unix.Unix_error _) | _ -> false
;;

let copy_to_temp_file ~temp_dir ~src =
  let src = Path.to_string src in
  Temp.String_path.try_paths
    ~dir:(Path.to_string temp_dir)
    ~prefix:"dune"
    ~suffix:"copy"
    ~f:(fun dst ->
      match Io.String_path.copy_file ~overwrite:false ~src ~dst () with
      | Ok () -> Ok (Ok dst)
      | Error (`Other (Unix.Unix_error (Unix.EEXIST, _, _)) | `Dst_is_a_dir) ->
        Error `Retry
      | Error (`Src_missing | `Src_is_a_dir) as err -> Ok err
      | Error (`Src_error exn) -> Ok (Error (`Other exn))
      | Error (`Other exn) ->
        Fpath.unlink_no_err dst;
        Ok (Error (`Other exn)))
;;

(* This function is like [Unix.link] but handles the "Too many links" error by
   creating a copy of the [src] in a temporary directory, then atomically
   replacing the [src] with the copy, and finally creating the requested [dst]
   by calling [Unix.link src dst] again.

   We hit the "Too many links" error because we store a lot of empty files in
   the cache, which all get deduplicated into the same cache entry. This
   function essentially deletes the "overlinked" entry from the cache, creating
   a fresh copy with a link count of 1. This leads to some duplication but it's
   negligible: we might store the empty file several times across all workspaces
   instead of just storing it once.

   If you need to debug this function, you can trigger the "Too many links"
   error by running [for i in {1..100000}; do ln $file tmp/$i; done], where the
   [$file] is the shared cache entry for the empty file. After that, no more
   hard links on [$file] will be allowed, triggering the [EMLINK] code path. *)
let user_error msg = User_error.E (User_error.make msg)

let link_even_if_there_are_too_many_links_already ~src ~dst =
  let src_s = Path.to_string src in
  let dst_s = Path.to_string dst in
  let link () =
    match Fpath.link ~src:src_s ~dst:dst_s with
    | Ok () -> Ok ()
    | Error `Not_found -> Error `Src_missing
    | Error `Already_exists -> Error `Already_exists
    | Error `Too_many_links -> Error `Too_many_links
    | Error ((`Cross_device | `Unsupported | `Other _) as err) ->
      let err, syscall, arg = Fpath.link_error_to_unix_error ~src:src_s err in
      Error (`Error (Unix.Unix_error (err, syscall, arg)))
  in
  match link () with
  | (Ok () | Error (`Src_missing | `Already_exists | `Error _)) as res -> res
  | Error `Too_many_links ->
    (match copy_to_temp_file ~temp_dir:(Lazy.force Layout.temp_dir) ~src with
     | Error `Src_missing -> Error `Src_missing
     | Error `Src_is_a_dir ->
       Error
         (`Error
             (user_error
                [ Pp.textf
                    "Cache entry %s is a directory"
                    (Path.to_string_maybe_quoted src)
                ]))
     | Error (`Other exn) -> Error (`Error exn)
     | Ok temp_file ->
       (* This replaces [src], which has too many links already, with a fresh
          copy we've just created in the [temp_file]. *)
       (match Fpath.rename ~src:temp_file ~dst:src_s with
        | Error err ->
          Fpath.unlink_no_err temp_file;
          let err = Fpath.rename_error_to_unix_error ~src:temp_file err in
          Error
            (`Error
                (user_error
                   [ Pp.textf
                       "Failed to replace overlinked cache entry %s"
                       (Path.to_string_maybe_quoted src)
                   ; Unix_error.Detailed.pp_reason err
                   ]))
        | Ok () ->
          (* This should now succeed. *)
          (match link () with
           | (Ok () | Error (`Src_missing | `Already_exists | `Error _)) as res -> res
           | Error `Too_many_links ->
             Error
               (`Error
                   (user_error
                      [ Pp.textf
                          "Cache entry %s still has too many hard links after copying"
                          (Path.to_string_maybe_quoted src)
                      ])))))
;;

let store_metadata ~mode ~rule_digest (artifacts : Digest.t Targets.Produced.t) =
  Targets.Produced.to_list_map artifacts ~f:(fun target digest ->
    { Artifacts.Metadata_entry.path = target; digest })
  |> Artifacts.Metadata_file.store ~mode ~rule_digest
;;

(* Computing digests can be slow, so we do that in parallel directly in
   [_build]. *)
let compute_digests_in_build_dir ~targets : Digest.t Targets.Produced.t Or_exn.t Fiber.t =
  let dir = Path.build targets.Targets.Produced.root in
  Fiber.collect_errors (fun () ->
    Targets.Produced.parallel_map targets ~f:(fun path executable ->
      let file = Path.append_local dir path in
      Dune_digest.file_with_executable_bit ~executable file))
  >>| Result.map_error ~f:(function
    | exn :: _ -> exn.Exn_with_backtrace.exn
    | [] -> Code_error.raise "Fiber.collect_errors returned empty error list" [])
;;

(* Deduplicate [path_in_build_dir] against an existing [path_in_cache] by
   staging a hard link in [temp_dir] and renaming it over [path_in_build_dir]. *)
let deduplicate_target ~temp_dir ~path_in_cache ~path_in_build_dir =
  match
    (* At first, we create a link in [temp_dir]. Doing this intermediate step
       allows us to keep the original target in case the link step fails. This
       might happen if the trimmer has just deleted [path_in_cache]. In this
       rare case, this function fails with an [Error], and so we might end up
       with some duplicates in the workspace. *)
    Temp.String_path.try_paths
      ~dir:(Path.to_string temp_dir)
      ~prefix:"dune"
      ~suffix:"dedup"
      ~f:(fun dst ->
        match
          link_even_if_there_are_too_many_links_already
            ~src:path_in_cache
            ~dst:(Path.of_string dst)
        with
        | Ok () -> Ok (Ok dst)
        | Error `Already_exists -> Error `Retry
        | Error `Src_missing ->
          Ok
            (Error
               (user_error
                  [ Pp.textf
                      "Cache entry %s disappeared during deduplication"
                      (Path.to_string_maybe_quoted path_in_cache)
                  ]))
        | Error (`Error exn) -> Ok (Error exn))
  with
  | Error e -> Store_result.Error e
  | Ok temp_file ->
    (* Now we can simply rename the temporary file into the target, knowing that
       the original target remains in place if the renaming fails.

       One curious case to think about is if the file in the cache happens to
       have the same inode as the file in the workspace. In that case this
       deduplication should be a no-op, but the [rename] operation has a quirk
       where [temp_file] can remain on disk. Cleaning up [temp_file] afterward
       handles both that case and rename failures. *)
    let res = Fpath.rename ~src:temp_file ~dst:(Path.to_string path_in_build_dir) in
    Fpath.unlink_no_err temp_file;
    (match res with
     | Ok () -> Already_present
     | Error err ->
       let err, syscall, arg = Fpath.rename_error_to_unix_error ~src:temp_file err in
       Store_result.Error (Unix.Unix_error (err, syscall, arg)))
;;

(* Refresh [path]'s ctime via [utimes(path, NULL)] so copy-mode trimming keeps
   recently stored or restored entries. *)
let touch_ctime path = Unix.utimes path 0.0 0.0

let store_file_to_cache ~mode ~temp_dir ~path_in_build_dir ~path_in_cache =
  match (mode : Mode.t) with
  | Hardlink ->
    (match Util.link_atomically ~src:path_in_build_dir ~dst:path_in_cache with
     | Ok -> Store_result.Stored
     | Error e -> Error e
     | Already_present -> deduplicate_target ~temp_dir ~path_in_cache ~path_in_build_dir)
  | Copy ->
    let path_in_cache_str = Path.to_string path_in_cache in
    (match touch_ctime path_in_cache_str with
     | () -> Already_present
     | exception Unix.Unix_error (Unix.EPERM, _, _) -> Already_present
     | exception (Unix.Unix_error (Unix.EACCES, _, _) as e) ->
       (match Fpath.exists path_in_cache_str with
        | true -> Already_present
        | false -> Store_result.Error e
        | exception exn -> Store_result.Error exn)
     | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
       (match copy_to_temp_file ~temp_dir ~src:path_in_build_dir with
        | Error `Src_missing ->
          Store_result.Error
            (user_error
               [ Pp.textf
                   "Target %s disappeared before it could be stored in the cache"
                   (Path.to_string_maybe_quoted path_in_build_dir)
               ])
        | Error `Src_is_a_dir ->
          Store_result.Error
            (user_error
               [ Pp.textf
                   "Target %s is a directory"
                   (Path.to_string_maybe_quoted path_in_build_dir)
               ])
        | Error (`Other e) -> Store_result.Error e
        | Ok temp_file ->
          (match
             Util.add_atomically
               ~mode:Copy
               ~src:(Path.of_string temp_file)
               ~dst:path_in_cache
           with
           | Ok -> Stored
           | Already_present -> Already_present
           | Error e -> Error e))
     | exception e -> Store_result.Error e)
;;

let store_to_cache ~mode ~temp_dir artifacts =
  Targets.Produced.foldi
    artifacts
    ~init:Store_result.empty
    ~f:(fun target digest results ->
      match results, digest with
      | Store_result.Error _, _ | _, None -> results
      | _, Some file_digest ->
        let path_in_build_dir =
          Path.build (Path.Build.append_local artifacts.root target)
        in
        let path_in_cache = Layout.file_path ~file_digest in
        let result =
          store_file_to_cache ~mode ~temp_dir ~path_in_build_dir ~path_in_cache
        in
        Store_result.combine results result)
;;

let store_artifacts ~mode ~rule_digest targets : Store_artifacts_result.t Fiber.t =
  compute_digests_in_build_dir ~targets
  >>= function
  | Error exn -> Fiber.return (Store_artifacts_result.Error (exn, None))
  | Ok artifacts ->
    let temp_dir = Lazy.force Layout.temp_dir in
    let store () =
      match store_to_cache ~mode ~temp_dir artifacts with
      | (Store_result.Error _ | Will_not_store_due_to_non_determinism _) as result ->
        result
      | (Stored | Already_present) as result ->
        Store_result.combine result (store_metadata ~mode ~rule_digest artifacts)
    in
    (match (mode : Mode.t) with
     | Hardlink -> Fiber.return (store ())
     | Copy ->
       ignore (Lazy.force Layout.file_storage_dir : Path.t);
       ignore (Lazy.force Layout.metadata_storage_dir : Path.t);
       Dune_scheduler.Scheduler.async_exn store)
    >>| Store_artifacts_result.of_store_result ~artifacts
;;

module File_restore = struct
  exception E of Digest.t Targets.Produced.t Restore_result.t

  let hardlink ~src ~dst =
    match link_even_if_there_are_too_many_links_already ~src ~dst with
    | Ok () -> ()
    | Error `Src_missing -> raise_notrace (E Not_found_in_cache)
    | Error `Already_exists ->
      raise_notrace
        (E
           (Error
              (user_error
                 [ Pp.textf
                     "Target %s already exists when restoring from cache"
                     (Path.to_string_maybe_quoted dst)
                 ])))
    | Error (`Error exn) -> raise_notrace (E (Error exn))
  ;;

  let copy ~src ~dst =
    (match Io.copy_file ~overwrite:true ~src ~dst () with
     | Ok () -> ()
     | Error `Src_missing -> raise_notrace (E Not_found_in_cache)
     | Error `Src_is_a_dir ->
       raise_notrace (E (Error (Failure "cache entry is a directory")))
     | Error `Dst_is_a_dir -> raise_notrace (E (Error (Failure "target is a directory")))
     | Error (`Src_error exn | `Other exn) -> raise_notrace (E (Error exn)));
    try touch_ctime (Path.to_string src) with
    | Unix.Unix_error _ -> ()
  ;;

  let create_all_or_none (mode : Mode.t) (artifacts : _ Targets.Produced.t) =
    let created_files = ref [] in
    let created_dirs = ref [] in
    let rec mk_dir (dir : Path.Local.t) =
      let path = Path.Build.append_local artifacts.root dir |> Path.Build.to_string in
      match Fpath.mkdir path with
      | `Created -> created_dirs := path :: !created_dirs
      | `Already_exists -> ()
      | `Missing_parent_directory ->
        (match Path.Local.parent dir with
         | Some parent when not (Path.Local.is_root parent) ->
           mk_dir parent;
           mk_dir dir
         | Some _ | None ->
           raise_notrace (E (Error (Unix.Unix_error (Unix.ENOENT, "mkdir", path)))))
      | exception (Unix.Unix_error _ as exn) -> raise_notrace (E (Error exn))
    in
    let mk_file file file_digest =
      let target = Path.Build.append_local artifacts.root file in
      let dst = Path.build target in
      let src = Layout.file_path ~file_digest in
      match mode with
      | Hardlink ->
        hardlink ~src ~dst;
        created_files := Path.Build.to_string target :: !created_files
      | Copy ->
        (* Registered before the copy, so that a copy that fails partway does
           not leave a partial file behind. *)
        created_files := Path.Build.to_string target :: !created_files;
        copy ~src ~dst
    in
    try Targets.Produced.iteri artifacts ~f:mk_file ~d:mk_dir with
    | exn ->
      List.iter !created_files ~f:Fpath.unlink_no_err;
      List.iter !created_dirs ~f:(fun dir ->
        try Unix.rmdir dir with
        | _ -> ());
      reraise exn
  ;;
end

let validate_restored_artifacts
      ~(targets : Targets.Validated.t)
      (artifacts : _ Targets.Produced.t)
  =
  let keys_equal_set map set =
    let keys = Filename.Array.Map.keys map in
    Filename.Array.Set.length keys = Filename.Set.cardinal set
    && Filename.Array.Set.fold keys ~init:true ~f:(fun key acc ->
      acc && Filename.Set.mem set key)
  in
  let rec no_file_dir_overlap
            ({ Targets.Produced.files; subdirs } : _ Targets.Produced.dir_contents)
    =
    Filename.Array.Set.are_disjoint
      (Filename.Array.Map.keys files)
      (Filename.Array.Map.keys subdirs)
    && not
         (Filename.Array.Map.exists subdirs ~f:(fun dir -> not (no_file_dir_overlap dir)))
  in
  let rec is_empty ({ Targets.Produced.files; subdirs } : _ Targets.Produced.dir_contents)
    =
    Filename.Array.Map.is_empty files
    && not (Filename.Array.Map.exists subdirs ~f:(fun dir -> not (is_empty dir)))
  in
  let { Targets.Produced.files; subdirs } = artifacts.contents in
  keys_equal_set files targets.files
  && keys_equal_set subdirs targets.dirs
  && (not (Filename.Array.Map.exists subdirs ~f:is_empty))
  && no_file_dir_overlap artifacts.contents
;;

let restore_artifacts ~mode ~rule_digest ~(targets : Targets.Validated.t) =
  Artifacts.list ~rule_digest
  |> Restore_result.bind ~f:(fun (entries : Artifacts.Metadata_entry.t list) ->
    match
      Path.Local.Map.of_list_map
        entries
        ~f:(fun { Artifacts.Metadata_entry.path; digest } -> path, digest)
    with
    | Error (path, _, _) ->
      Restore_result.Error
        (Failure
           (sprintf "Duplicate path %S in cache metadata" (Path.Local.to_string path)))
    | Ok files ->
      let artifacts = Targets.Produced.of_files targets.root files in
      if not (validate_restored_artifacts ~targets artifacts)
      then
        Restore_result.Error
          (Failure "Cache metadata entries do not match declared rule targets")
      else (
        try
          File_restore.create_all_or_none mode artifacts;
          Restored artifacts
        with
        | File_restore.E result ->
          (* If [result] is [Not_found_in_cache] then one of the entries mentioned in
             the metadata is missing. The trimmer will eventually delete such "broken"
             metadata, so it is reasonable to consider that this [rule_digest] is not
             found in the cache. *)
          result))
;;

let on_miss ~rule_digest ~targets (reason : Miss_reason.t) =
  let always_emit =
    match reason with
    | Error _ | Rerunning_for_reproducibility_check -> true
    | _ -> false
  in
  let event () =
    let reason = Miss_reason.to_string reason in
    let head = Targets.Validated.head targets in
    let rule_digest = Dune_digest.to_string rule_digest in
    Dune_trace.Event.Cache.shared (`Miss reason) ~rule_digest ~head
  in
  if always_emit
  then Dune_trace.always_emit (event ())
  else Dune_trace.emit ~buffered:true Cache event;
  None
;;

let on_restore_result ~rule_digest ~targets = function
  | Restore_result.Not_found_in_cache ->
    on_miss ~rule_digest ~targets Miss_reason.Not_found_in_cache
  | Error exn -> on_miss ~rule_digest ~targets (Error (Printexc.to_string exn))
  | Restored artifacts ->
    (* it's a small departure from the general "debug cache" semantics that
       we're also printing successes, but it can be useful to see successes
       too if the goal is to understand when and how the file in the build
       directory appeared *)
    Dune_trace.emit ~buffered:true Cache (fun () ->
      let head = Targets.Validated.head targets in
      Dune_trace.Event.Cache.shared
        `Hit
        ~rule_digest:(Dune_digest.to_string rule_digest)
        ~head);
    Some artifacts
;;

let try_to_restore_from_shared_cache ~mode ~rule_digest ~(targets : Targets.Validated.t)
  : Digest.t Targets.Produced.t option Fiber.t
  =
  let restore () = restore_artifacts ~mode ~rule_digest ~targets in
  match (mode : Mode.t) with
  | Hardlink -> Fiber.return (on_restore_result ~rule_digest ~targets (restore ()))
  | Copy ->
    (* Background threads must not force a shared lazy value concurrently.
       Force the cache directory paths here before handing off to the thread
       pool. *)
    ignore (Lazy.force Layout.metadata_storage_dir : Path.t);
    ignore (Lazy.force Layout.file_storage_dir : Path.t);
    Dune_scheduler.Scheduler.async_exn restore >>| on_restore_result ~rule_digest ~targets
;;

let lookup ~can_go_in_shared_cache ~rule_digest ~targets
  : Digest.t Targets.Produced.t option Fiber.t
  =
  if not can_go_in_shared_cache
  then Fiber.return (on_miss ~rule_digest ~targets Miss_reason.Cannot_go_in_shared_cache)
  else (
    match !config with
    | Disabled -> Fiber.return (on_miss ~rule_digest ~targets Miss_reason.Cache_disabled)
    | Enabled { storage_mode = mode; reproducibility_check } ->
      if Shared_cache_config.Reproducibility_check.sample reproducibility_check
      then
        (* CR-someday amokhov: Here we re-execute the rule, as in Jenga. To make
           [check_probability] more meaningful, we could first make sure that
           the shared cache actually does contain an entry for [rule_digest]. *)
        Fiber.return
          (on_miss ~rule_digest ~targets Miss_reason.Rerunning_for_reproducibility_check)
      else try_to_restore_from_shared_cache ~mode ~rule_digest ~targets)
;;

(* If this function fails to store the rule to the shared cache, it returns
   [None] because we don't want this to be a catastrophic error. We simply log
   this incident and continue without saving the rule to the shared cache. *)
let try_to_store_to_shared_cache ~mode ~rule_digest ~loc ~produced_targets
  : Digest.t Targets.Produced.t option Fiber.t
  =
  let hex = Digest.to_string rule_digest in
  let pp_error msg =
    Pp.textf
      "cache store error [%s]: %s after executing action at %s"
      hex
      msg
      (Loc.to_file_colon_line loc)
  in
  match
    Targets.Produced.map_with_errors
      produced_targets
      ~f:(fun target ->
        match prepare_file target with
        | Some executable -> Ok executable
        | None -> Error ())
      ~d:(fun target -> if prepare_dir target then Ok () else Error ())
  with
  | Error errors ->
    Log.info
      "cache store target creation errors"
      [ ( "failed"
        , Dyn.list (fun (t, _) -> Path.Build.to_dyn t) (Nonempty_list.to_list errors) )
      ];
    Fiber.return None
  | Ok targets ->
    store_artifacts ~mode ~rule_digest targets
    >>| (function
     | Stored targets_and_digests ->
       Log.info "cache store success" [ "hex", Dyn.string hex ];
       Some targets_and_digests
     | Already_present targets_and_digests ->
       Log.info "cache store skipped: already present" [ "hex", Dyn.string hex ];
       Some targets_and_digests
     | Error (Unix.Unix_error (Unix.EXDEV, _, file), artifacts) ->
       (* We cannot hardlink across partitions so we kindly let the user know
         that they should use copy cache instead. *)
       Log.info
         "cache store error"
         [ "hex", Dyn.string hex
         ; "file", Dyn.string file
         ; "reason", Dyn.string "cannot link between file systems"
         ];
       artifacts
     | Error (exn, artifacts) ->
       Log.info "cache store error" [ "error", Dyn.string (Printexc.to_string exn) ];
       artifacts
     | Will_not_store_due_to_non_determinism (targets_and_digests, sexp) ->
       (* CR-someday amokhov: We should systematically log all warnings. *)
       Log.info
         "cache store non-deterministic"
         [ "sexp", Dyn.string (Sexp.to_string sexp) ];
       User_warning.emit [ pp_error (Sexp.to_string sexp) ];
       Some targets_and_digests)
;;

module File_digest = struct
  let refresh_async stats path =
    let path = Path.build path in
    Digest_result.path_with_unix_stats_async ~allow_dirs:false path stats
  ;;

  let refresh path =
    let open Digest_result.Error in
    match Unix.lstat (Path.Build.to_string path) with
    | exception Unix.Unix_error (ENOENT, _, _) -> Fiber.return (Error No_such_file)
    | exception exn -> Fiber.return (Error (Digest_result.Error.of_exn exn))
    | stats ->
      (match stats.st_kind with
       | S_LNK ->
         (match Unix.stat (Path.Build.to_string path) with
          | stats -> refresh_async stats path
          | exception Unix.Unix_error (ENOENT, _, _) ->
            Fiber.return (Error Broken_symlink)
          | exception exn -> Fiber.return (Error (Digest_result.Error.of_exn exn)))
       | S_REG ->
         let perm = remove_write_permissions stats.st_perm in
         if perm = stats.st_perm
         then refresh_async stats path
         else (
           match Unix.chmod (Path.Build.to_string path) perm with
           | () -> refresh_async { stats with st_perm = perm } path
           | exception exn -> Fiber.return (Error (Digest_result.Error.of_exn exn)))
       | _ -> refresh_async stats path)
  ;;
end

let compute_target_digests_or_raise_error ~loc ~produced_targets
  : Digest.t Targets.Produced.t Fiber.t
  =
  let* () = Fiber.return () in
  let compute_digest =
    (* Remove write permissions on targets. A first theoretical reason is that
       the build process should be a computational graph and targets should
       not change state once built. A very practical reason is that enabling
       the cache will remove write permission because of hardlink sharing
       anyway, so always removing them enables to catch mistakes earlier. *)
    File_digest.refresh
  in
  Targets.Produced.map_with_errors_fiber ~f:compute_digest produced_targets
  >>| function
  | Ok result -> result
  | Error errors ->
    let missing, errors =
      let { Targets.Produced.root; _ } = produced_targets in
      let process_target (target, error) =
        if Digest_result.Error.no_such_file error
        then Either.Left target
        else (
          let error =
            match error with
            | Unexpected_kind S_DIR
              when Path.Build.equal (Path.Build.parent_exn target) root ->
              Pp.textf
                "Directory produced for a file target. Use (dir %s)."
                (Path.Build.basename target |> Filename.to_string)
            | _ -> Digest_result.Error.pp error (Path.build target)
          in
          Either.Right (target, error))
      in
      Nonempty_list.to_list errors |> List.partition_map ~f:process_target
    in
    (match missing, errors with
     | [], [] ->
       (* This is impossible because [errors] is non-empty and [List.partition_map]
          on a non empty list should also return at least one list that isn't empty.
          Unfortunately, the type of such a [Nonempty_list.partition_map] would be
          rather awkward. *)
       Code_error.raise
         "compute_target_digests_or_raise_error: this is impossible because we should at \
          least be showing the original error"
         [ "targets", Targets.Produced.to_dyn produced_targets ]
     | missing, errors ->
       User_error.raise
         ~loc
         ((match missing with
           | [] -> []
           | _ ->
             [ Pp.textf "Rule failed to generate the following targets:"
             ; List.sort missing ~compare:Path.Build.compare
               |> List.map ~f:Path.build
               |> Pp.enumerate ~f:Path.pp
             ])
          @
          match errors with
          | [] -> []
          | _ ->
            [ Pp.textf "Error trying to read targets after a rule was run:"
            ; List.sort errors ~compare:(fun x y -> Path.Build.compare (fst x) (fst y))
              |> Pp.enumerate ~f:(fun (target, error) ->
                Pp.concat ~sep:(Pp.verbatim ": ") [ Path.pp (Path.build target); error ])
            ]))
;;

let examine_targets_and_store
      ~can_go_in_shared_cache
      ~loc
      ~rule_digest
      ~(produced_targets : unit Targets.Produced.t)
  : Digest.t Targets.Produced.t Fiber.t
  =
  match !config with
  | Enabled { storage_mode = mode; reproducibility_check = _ } when can_go_in_shared_cache
    ->
    try_to_store_to_shared_cache ~mode ~rule_digest ~produced_targets ~loc
    >>= (function
     | Some produced_targets_with_digests -> Fiber.return produced_targets_with_digests
     | None -> compute_target_digests_or_raise_error ~loc ~produced_targets)
  | _ -> compute_target_digests_or_raise_error ~loc ~produced_targets
;;
