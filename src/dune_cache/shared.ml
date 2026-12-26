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

module Target = struct
  type t =
    | File of { executable : bool }
    | Directory

  let executable = function
    | File { executable } -> executable
    | Directory -> Code_error.raise "Target.executable called on directory target" []
  ;;

  let create path =
    let path = Path.Build.to_string path in
    match Unix.lstat path with
    | { Unix.st_kind = Unix.S_REG; st_perm; _ } ->
      let mode = Permissions.Mode.of_int st_perm in
      let chmod_ok =
        if Permissions.test_any Permissions.write mode
        then (
          match Unix.chmod path (remove_write_permissions st_perm) with
          | () -> true
          | exception Unix.Unix_error _ -> false)
        else true
      in
      if chmod_ok
      then Some (File { executable = Permissions.test Permissions.execute mode })
      else None
    | { Unix.st_kind = Unix.S_DIR; st_perm; _ } ->
      let mode = Permissions.Mode.of_int st_perm in
      (* Adding "executable" permissions to directories mean we can traverse them. *)
      let chmod_ok =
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
      in
      if chmod_ok then Some Directory else None
    | (exception Unix.Unix_error _) | _ -> None
  ;;
end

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
let link_even_if_there_are_too_many_links_already ~src ~dst =
  try Fpath.link (Path.to_string src) (Path.to_string dst) with
  | Unix.Unix_error (Unix.EMLINK, _, _) ->
    Temp.with_temp_file
      ~dir:(Lazy.force Layout.temp_dir)
      ~prefix:"dune"
      ~suffix:"copy"
      ~f:(function
      | Error e -> raise e
      | Ok temp_file ->
        Io.copy_file_exn ~overwrite:true ~src ~dst:temp_file ();
        (* This replaces [src], which has too many links already, with a fresh
           copy we've just created in the [temp_file]. *)
        let src = Path.to_string src in
        Fpath.rename_exn (Path.to_string temp_file) src;
        (* This should now succeed. *)
        Fpath.link src (Path.to_string dst))
;;

let store_metadata ~mode ~rule_digest (artifacts : Digest.t Targets.Produced.t) =
  Targets.Produced.to_list_map artifacts ~f:(fun target digest ->
    { Artifacts.Metadata_entry.path = target; digest })
  |> Artifacts.Metadata_file.store ~mode ~rule_digest
;;

(* Step I of [store_skipping_metadata].

     If any of the targets couldn't be stored in the temporary directory, then
     the result is [Error] with the corresponding exception. Otherwise, the
     result is [Ok ()]. *)
let store_targets_to ~temp_dir ~(targets : _ Targets.Produced.t) ~mode : unit Or_exn.t =
  let portable_hardlink_or_copy =
    match (mode : Mode.t) with
    | Hardlink -> Io.portable_hardlink ~overwrite:true
    | Copy -> fun ~src ~dst -> Io.copy_file_exn ~overwrite:true ~src ~dst ()
  in
  Result.try_with (fun () ->
    (* CR-someday rleshchinskiy: We recreate the directory structure here but it might be
         simpler to just use file digests instead of file names and no subdirectories. *)
    (* The comment above seems outdated wrt. 'no subdirectories'... *)
    Targets.Produced.iteri
      targets
      ~d:(fun dir -> Path.mkdir_p (Path.append_local temp_dir dir))
      ~f:(fun file _ ->
        let path_in_build_dir = Path.build (Path.Build.append_local targets.root file) in
        let path_in_temp_dir = Path.append_local temp_dir file in
        portable_hardlink_or_copy ~src:path_in_build_dir ~dst:path_in_temp_dir))
;;

(* Step II of [store_skipping_metadata].

     Computing digests can be slow, so we do that in parallel. *)
let compute_digests_in ~dir ~targets : Digest.t Targets.Produced.t Or_exn.t Fiber.t =
  Fiber.collect_errors (fun () ->
    Targets.Produced.parallel_map targets ~f:(fun path target ->
      let executable = Target.executable target in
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
    let temp_file =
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
          | () -> Ok dst
          | exception Unix.Unix_error (Unix.EEXIST, _, _) -> Error `Retry)
    in
    (* Now we can simply rename the temporary file into the target, knowing that
       the original target remains in place if the renaming fails.

       One curious case to think about is if the file in the cache happens to
       have the same inode as the file in the workspace. In that case this
       deduplication should be a no-op, but the [rename] operation has a quirk
       where [temp_file] can remain on disk. Cleaning up [temp_file] in
       [finally] handles both that case and rename failures. *)
    Exn.protect
      ~f:(fun () -> Fpath.rename_exn temp_file (Path.to_string path_in_build_dir))
      ~finally:(fun () -> Fpath.unlink_no_err temp_file)
  with
  | exception e -> Store_result.Error e
  | () -> Already_present
;;

(* Step III of [store_skipping_metadata]. *)
let store_to_cache_from ~temp_dir ~mode artifacts =
  Targets.Produced.foldi
    artifacts
    ~init:Store_result.empty
    ~f:(fun target digest results ->
      match results, digest with
      | Store_result.Error _, _ -> results
      | _, None ->
        (* No digest means [target] is a directory, simply ignore it. *)
        results
      | _, Some file_digest ->
        let path_in_temp_dir = Path.append_local temp_dir target in
        let path_in_cache = Layout.file_path ~file_digest in
        let result =
          match
            ( (mode : Mode.t)
            , Util.add_atomically ~mode ~src:path_in_temp_dir ~dst:path_in_cache )
          with
          | Hardlink, Already_present ->
            (* We end up here if the cache already contains an entry for this
               artifact. We deduplicate by keeping only one copy, in the cache. *)
            let path_in_build_dir =
              Path.build (Path.Build.append_local artifacts.root target)
            in
            deduplicate_target ~temp_dir ~path_in_cache ~path_in_build_dir
          | _, Error e -> Error e
          | _, Ok -> Stored
          | Copy, Already_present -> Already_present
        in
        Store_result.combine results result)
;;

let store_hardlinks_to_cache ~temp_dir artifacts =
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
          match Util.link_atomically ~src:path_in_build_dir ~dst:path_in_cache with
          | Ok -> Store_result.Stored
          | Error e -> Error e
          | Already_present ->
            deduplicate_target ~temp_dir ~path_in_cache ~path_in_build_dir
        in
        Store_result.combine results result)
;;

let store_skipping_metadata ~mode ~targets : Store_artifacts_result.t Fiber.t =
  match (mode : Mode.t) with
  | Hardlink ->
    compute_digests_in ~dir:(Path.build targets.Targets.Produced.root) ~targets
    >>| (function
     | Error exn -> Store_artifacts_result.Error (exn, None)
     | Ok artifacts ->
       let temp_dir = Lazy.force Layout.temp_dir in
       let result = store_hardlinks_to_cache ~temp_dir artifacts in
       Store_artifacts_result.of_store_result ~artifacts result)
  | Copy ->
    Fiber.Temp.with_temp_dir
      ~parent_dir:(Lazy.force Layout.temp_dir)
      ~prefix:"dune"
      ~suffix:"artifacts"
      ~f:(function
      | Error exn -> Fiber.return (Store_artifacts_result.Error (exn, None))
      | Ok temp_dir ->
        Dune_scheduler.Scheduler.async_exn (fun () ->
          store_targets_to ~temp_dir ~targets ~mode)
        >>= (function
         | Error exn -> Fiber.return (Store_artifacts_result.Error (exn, None))
         | Ok () ->
           compute_digests_in ~dir:temp_dir ~targets
           >>| (function
            | Error exn -> Store_artifacts_result.Error (exn, None)
            | Ok artifacts ->
              let result = store_to_cache_from ~temp_dir ~mode artifacts in
              Store_artifacts_result.of_store_result ~artifacts result)))
;;

let store_artifacts ~mode ~rule_digest targets : Store_artifacts_result.t Fiber.t =
  let+ result = store_skipping_metadata ~mode ~targets in
  match result with
  | (Error _ | Will_not_store_due_to_non_determinism _) as res -> res
  | Stored artifacts ->
    store_metadata ~mode ~rule_digest artifacts
    |> Store_result.combine Stored
    |> Store_artifacts_result.of_store_result ~artifacts
  | Already_present artifacts ->
    store_metadata ~mode ~rule_digest artifacts
    |> Store_artifacts_result.of_store_result ~artifacts
;;

module File_restore = struct
  exception E of Digest.t Targets.Produced.t Restore_result.t

  module Unwind : sig
    type t

    val make : unit -> t
    val push : t -> (unit -> unit) -> unit
    val unwind : t -> unit
  end = struct
    type t = (unit -> unit) list ref

    let make () = ref []
    let push t f = t := f :: !t

    let unwind t =
      List.iter !t ~f:(fun f ->
        try f () with
        | _ -> ());
      t := []
    ;;
  end

  let hardlink ~src ~dst =
    try link_even_if_there_are_too_many_links_already ~src ~dst with
    | Unix.Unix_error (Unix.ENOENT, _, _) -> raise_notrace (E Not_found_in_cache)
    | exn -> raise_notrace (E (Error exn))
  ;;

  let copy ~src ~dst =
    (match Io.copy_file ~overwrite:true ~src ~dst () with
     | Ok () -> ()
     | Error `Src_missing -> raise_notrace (E Not_found_in_cache)
     | Error `Src_is_a_dir ->
       raise_notrace (E (Error (Failure "cache entry is a directory")))
     | Error `Dst_is_a_dir -> raise_notrace (E (Error (Failure "target is a directory")))
     | Error (`Src_error exn | `Other exn) -> raise_notrace (E (Error exn)));
    (* Refresh [src]'s ctime via a no-op chmod so copy-mode trimming keeps
       recently restored entries. *)
    let src = Path.to_string src in
    match Unix.stat src with
    | exception Unix.Unix_error _ -> ()
    | stats ->
      (try Unix.chmod src stats.st_perm with
       | Unix.Unix_error _ -> ())
  ;;

  let create_all_or_none (mode : Mode.t) (artifacts : _ Targets.Produced.t) =
    let unwind = Unwind.make () in
    let rec mk_dir (dir : Path.Local.t) =
      (match Path.Local.parent dir with
       | Some parent when not (Path.Local.is_root parent) -> mk_dir parent
       | Some _ | None -> ());
      let path = Path.build (Path.Build.append_local artifacts.root dir) in
      if not (Fpath.exists (Path.to_string path))
      then (
        (try Path.mkdir_p path with
         | Unix.Unix_error _ as exn -> raise_notrace (E (Error exn)));
        Unwind.push unwind (fun () -> Unix.rmdir (Path.to_string path)))
    in
    let mk_file file file_digest =
      let target = Path.Build.append_local artifacts.root file in
      let dst = Path.build target in
      let src = Layout.file_path ~file_digest in
      (* Registered before the restore, so that a restore that fails partway
         does not leave a partial file behind. *)
      Unwind.push unwind (fun () -> Fpath.unlink_no_err (Path.Build.to_string target));
      match mode with
      | Hardlink -> hardlink ~src ~dst
      | Copy -> copy ~src ~dst
    in
    try Targets.Produced.iteri artifacts ~f:mk_file ~d:mk_dir with
    | exn ->
      Unwind.unwind unwind;
      reraise exn
  ;;
end

let restore_artifacts ~mode ~rule_digest ~target_dir =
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
      let artifacts = Targets.Produced.of_files target_dir files in
      (try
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

let try_to_restore_from_shared_cache ~mode ~rule_digest ~(targets : Targets.Validated.t)
  : (Digest.t Targets.Produced.t, Miss_reason.t) Hit_or_miss.t Fiber.t
  =
  let* () = Fiber.return () in
  let restore () = restore_artifacts ~mode ~rule_digest ~target_dir:targets.root in
  let+ result =
    match (mode : Mode.t) with
    | Hardlink ->
      (* In [Hardlink] mode a restore is a few fast system calls, and the
         fallback for [EMLINK] uses [Temp], which is not thread safe. *)
      Fiber.return (restore ())
    | Copy ->
      (* Background threads must not force a shared lazy value concurrently.
         Force the cache directory paths here before handing off to the thread
         pool. *)
      ignore (Lazy.force Layout.metadata_storage_dir : Path.t);
      ignore (Lazy.force Layout.file_storage_dir : Path.t);
      Dune_scheduler.Scheduler.async_exn restore
  in
  match result with
  | Not_found_in_cache -> Hit_or_miss.Miss Miss_reason.Not_found_in_cache
  | Error exn -> Miss (Error (Printexc.to_string exn))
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
    Hit_or_miss.Hit artifacts
;;

let lookup_impl ~rule_digest ~targets =
  match !config with
  | Disabled -> Fiber.return (Hit_or_miss.Miss Miss_reason.Cache_disabled)
  | Enabled { storage_mode = mode; reproducibility_check } ->
    if Shared_cache_config.Reproducibility_check.sample reproducibility_check
    then
      (* CR-someday amokhov: Here we re-execute the rule, as in Jenga. To make
          [check_probability] more meaningful, we could first make sure that
          the shared cache actually does contain an entry for [rule_digest]. *)
      Fiber.return (Hit_or_miss.Miss Miss_reason.Rerunning_for_reproducibility_check)
    else try_to_restore_from_shared_cache ~mode ~rule_digest ~targets
;;

let lookup ~can_go_in_shared_cache ~rule_digest ~targets
  : Digest.t Targets.Produced.t option Fiber.t
  =
  (if can_go_in_shared_cache
   then lookup_impl ~rule_digest ~targets
   else Fiber.return (Hit_or_miss.Miss Miss_reason.Cannot_go_in_shared_cache))
  >>| function
  | Hit result -> Some result
  | Miss (reason : Miss_reason.t) ->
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
        match Target.create target with
        | Some (File _ as target) -> Ok target
        | Some Directory | None -> Error ())
      ~d:(fun target ->
        match Target.create target with
        | Some Directory -> Ok ()
        | Some (File _) | None -> Error ())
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
    >>= (function
     | Stored targets_and_digests ->
       Log.info "cache store success" [ "hex", Dyn.string hex ];
       Fiber.return (Some targets_and_digests)
     | Already_present targets_and_digests ->
       Log.info "cache store skipped: already present" [ "hex", Dyn.string hex ];
       Fiber.return (Some targets_and_digests)
     | Error (Unix.Unix_error (Unix.EXDEV, _, file), artifacts) ->
       (* We cannot hardlink across partitions so we kindly let the user know
            that they should use copy cache instead. *)
       Log.info
         "cache store error"
         [ "hex", Dyn.string hex
         ; "file", Dyn.string file
         ; "reason", Dyn.string "cannot link between file systems"
         ];
       Fiber.return artifacts
     | Error (exn, artifacts) ->
       Log.info "cache store error" [ "error", Dyn.string (Printexc.to_string exn) ];
       Fiber.return artifacts
     | Will_not_store_due_to_non_determinism (targets_and_digests, sexp) ->
       (* CR-someday amokhov: We should systematically log all warnings. *)
       Log.info
         "cache store non-deterministic"
         [ "sexp", Dyn.string (Sexp.to_string sexp) ];
       User_warning.emit [ pp_error (Sexp.to_string sexp) ];
       Fiber.return (Some targets_and_digests))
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
