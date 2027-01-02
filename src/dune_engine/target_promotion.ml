open Import

(* [To_delete] is used mostly to implement [dune clean]. It is an imperfect
   heuristic, in particular it can go wrong if:

   - the user deletes .to-delete-in-source-tree file

   - the user edits a previously promoted file with the intention of keeping it
     in the source tree, or creates a new file with the same name. *)
module To_delete = struct
  module P = Dune_util.Persistent.Make (struct
      type t = Path.Source.Set.t

      let name = "PROMOTED-TO-DELETE"
      let sharing = true
      let version = 4
      let repr = Repr.abstract Path.Source.Set.to_dyn
    end)

  let fn = Path.relative Path.build_dir ".to-delete-in-source-tree"

  (* [db] is used to accumulate promoted files from rules. *)
  let db = lazy (ref (Option.value ~default:Path.Source.Set.empty (P.load fn)))
  let get_db () = !(Lazy.force db)
  let needs_dumping = ref false

  let add p =
    let db = Lazy.force db in
    if Path.Source.Set.mem !db p
    then ()
    else (
      db := Path.Source.Set.add !db p;
      needs_dumping := true)
  ;;

  let remove p =
    let db = Lazy.force db in
    if Path.Source.Set.mem !db p
    then (
      db := Path.Source.Set.remove !db p;
      needs_dumping := true)
  ;;

  let dump () =
    if !needs_dumping && Path.build_dir_exists ()
    then (
      needs_dumping := false;
      get_db () |> P.dump fn)
  ;;
end

let save = To_delete.dump
let files_in_source_tree_to_delete () = To_delete.get_db ()

(* Every promotion keeps files open, so limit how many run at the same time to
   stay below the limit on open files. *)
let promotion_throttle = lazy (Fiber.Throttle.create 8)

let promote_target_if_not_up_to_date
      ~src
      ~src_digest
      ~dst
      ~promote_source
      ~promote_until_clean
  =
  let open Fiber.O in
  if promote_until_clean then To_delete.add dst else To_delete.remove dst;
  (* It is OK to use [Fs_memo.Untracked.file_digest] here because below we use
     the tracked [Fs_memo.file_digest] to subscribe to the promotion result. *)
  match
    Fs_memo.Untracked.file_digest (In_source_dir dst)
    |> Dune_digest.Digest_result.to_option
  with
  | Some dst_digest when Digest.equal src_digest dst_digest ->
    (* CR-someday amokhov: We skip promotion if [src_digest = dst_digest] but
       this only works if [src] has no artifact substitution placeholders.
       Artifact substitution changes [dst]'s contents and digest, which makes
       this equality check ineffective. As a result, Dune currently executes
       [promote_source] on all such targets on every start-up. We should fix
       this, perhaps, by making artifact substitution a field of [promote]. *)
    Fiber.return false
  | _ ->
    Dune_trace.emit Promote (fun () -> Dune_trace.Event.Promote.promote src dst);
    (* The file in the build directory might be read-only if it comes from the
       shared cache. However, we want the file in the source tree to be
       writable by the user, so we explicitly set the user writable bit. *)
    let chmod = Permissions.add Permissions.write in
    let+ () =
      Fiber.Throttle.run (Lazy.force promotion_throttle) ~size:1 ~f:(fun () ->
        promote_source ~chmod ~delete_dst_if_it_is_a_directory:true ~src ~dst)
    in
    true
;;

let subscribe_to_promoted_target ~dst ~promoted =
  let open Fiber.O in
  let+ dst_digest_result =
    Memo.run (Fs_memo.file_digest ~force_update:promoted (In_source_dir dst))
  in
  match Dune_digest.Digest_result.to_option dst_digest_result with
  | Some dst_digest ->
    (* It's tempting to assert [src_digest = dst_digest] here but it turns out
       this is not necessarily true: artifact substitution can change the
       contents of promoted files. *)
    ignore dst_digest
  | None ->
    Code_error.raise
      (sprintf "Could not compute digest of promoted file %S" (Path.Source.to_string dst))
      [ "dst_digest_result", Dune_digest.Digest_result.to_dyn dst_digest_result ]
;;

(* CR-someday amokhov: If a build causes N file promotions, Dune can potentially
   restart N times, which is pretty bad. It doesn't seem possible to avoid this
   with our current infrastructure. One way to improve the situation is to batch
   file promotions. Another approach is to make restarts really cheap, so that
   we don't care any more, for example, by introducing reverse dependencies in
   Memo (and/or by having smarter cancellations). *)
let promote ~(targets : _ Targets.Produced.t) ~(promote : Rule.Promote.t) ~promote_source =
  let open Fiber.O in
  (* Map target paths taking into account the (promote (into <dir>)) field. *)
  let* destination_root =
    let source_root = Path.Build.drop_build_context_exn targets.root in
    match promote.into with
    | None -> Fiber.return source_root
    | Some { loc; dir = into_dir } ->
      let into_dir = Path.Source.relative source_root into_dir ~error_loc:loc in
      let promote_into_error ~unix_error msg =
        let extra_messages =
          match unix_error with
          | None -> []
          | Some error -> [ Unix_error.Detailed.pp_reason error ]
        in
        User_error.raise
          ~needs_stack_trace:true
          ~loc
          (msg (Path.Source.to_string into_dir) :: extra_messages)
      in
      Fs_memo.path_kind (In_source_dir into_dir)
      |> Memo.run
      >>| (function
       | Ok S_DIR | Error (ENOENT, _, _) -> into_dir
       | Ok _other_kind ->
         promote_into_error ~unix_error:None (Pp.textf "%S is not a directory.")
       | Error unix_error ->
         promote_into_error
           ~unix_error:(Some unix_error)
           (Pp.textf "Cannot promote to directory %S."))
  in
  let relocate = Path.Source.append_local destination_root in
  let promote_until_clean =
    match promote.lifetime with
    | Until_clean -> true
    | Unlimited -> false
  in
  let directory_target_error ~unix_error ~dst_dir msgs =
    User_error.raise
      ~needs_stack_trace:true
      (Pp.textf "Cannot promote files to %S." (Path.to_string dst_dir)
       :: Unix_error.Detailed.pp_reason unix_error
       :: msgs)
  in
  let create_directory_if_needed ~dir =
    let dst_dir = relocate dir in
    if not (Path.Source.is_root dst_dir)
    then if promote_until_clean then To_delete.add dst_dir else To_delete.remove dst_dir;
    (* It is OK to use [Untracked.path_stat] on [dst_dir] here because below we
       will use [Fs_memo.dir_contents] to subscribe to [dst_dir]'s contents, so
       Dune will notice its deletion. Furthermore, if we used a tracked version,
       [Path.mkdir_p] below would generate an unnecessary file-system event. *)
    match Fs_memo.Untracked.path_stat (In_source_dir dst_dir) with
    | Ok { st_kind = S_DIR; _ } -> ()
    | Error (ENOENT, _, _) -> Path.mkdir_p (Path.source dst_dir)
    | Ok _ | Error _ ->
      (* Try to delete any unexpected stuff out of the way. In future, we might
         want to make this aggressive cleaning behaviour conditional. *)
      let dst_dir = Path.source dst_dir in
      (match
         Unix_error.Detailed.catch
           (fun () ->
              Fpath.unlink_no_err (Path.to_string dst_dir);
              Path.mkdir_p dst_dir)
           ()
       with
       | Ok () -> ()
       | Error unix_error -> directory_target_error ~unix_error ~dst_dir [])
  in
  (* Here we know that the promotion directory exists but we may need to create
     additional subdirectories for [targets.dirs]. *)
  Targets.Produced.iter_dirs targets ~f:(fun dir -> create_directory_if_needed ~dir);
  let* () =
    (* Select targets taking into account the (promote (only <glob>)) field. *)
    let selected_for_promotion : Path.Local.t -> bool =
      match promote.only with
      | None -> fun (_ : Path.Local.t) -> true
      | Some pred -> fun target -> Predicate.test pred (Path.Local.basename target)
    in
    let files =
      Targets.Produced.all_files_seq targets
      |> Seq.filter_map ~f:(fun (src, src_digest) ->
        match selected_for_promotion src with
        | false -> None
        | true -> Some (Path.Build.append_local targets.root src, src_digest, relocate src))
      |> List.of_seq
    in
    (* Workaround for an underlying [Fs_memo] bug: subscribing to a promoted
       file via [Fs_memo.file_digest] registers a file-watcher watch on its
       parent directory, so interleaving file writes with subscriptions can
       race and emit spurious self-inflicted file-watcher events for sibling
       targets in newly created directories. Finish all promotions before
       subscribing to their digests. *)
    let* promoted_files =
      Fiber.parallel_map files ~f:(fun (src, src_digest, dst) ->
        let+ promoted =
          promote_target_if_not_up_to_date
            ~src
            ~src_digest
            ~dst
            ~promote_source
            ~promote_until_clean
        in
        dst, promoted)
    in
    Fiber.parallel_iter promoted_files ~f:(fun (dst, promoted) ->
      subscribe_to_promoted_target ~dst ~promoted)
  in
  (* There can be some files or directories left over from earlier builds, so we
     need to remove them from [targets]. *)
  let remove_stale_files_and_subdirectories ~dir =
    let dst_dir = relocate dir in
    let dst_dir_path = Path.source dst_dir in
    (match Path.Untracked.readdir_unsorted_with_kinds dst_dir_path with
     | Error unix_error -> directory_target_error ~unix_error ~dst_dir:dst_dir_path []
     | Ok entries ->
       let build_dir = Path.Build.append_local targets.root dir in
       List.iter entries ~f:(fun (file_name, kind) ->
         match (kind : File_kind.t) with
         | S_REG ->
           if
             not
               (Targets.Produced.mem
                  targets
                  (Path.Build.relative_fname build_dir file_name))
           then
             Fpath.unlink_no_err
               (Path.to_string (Path.relative_fname dst_dir_path file_name))
         | S_DIR ->
           let src_dir = Path.Build.relative_fname build_dir file_name in
           if not (Targets.Produced.mem_dir targets src_dir)
           then Path.rm_rf (Path.relative_fname dst_dir_path file_name)
         | _kind ->
           Fpath.unlink_no_err
             (Path.to_string (Path.relative_fname dst_dir_path file_name))));
    (* Subscribe to the post-cleanup directory listing so that if a user later
       creates a file inside the directory target, this function will rerun and
       remove it, without caching the pre-deletion listing. *)
    Fs_memo.dir_contents ~force_update:true (In_source_dir dst_dir)
    |> Memo.run
    >>| function
    | Error unix_error -> directory_target_error ~unix_error ~dst_dir:dst_dir_path []
    | Ok _ -> ()
  in
  Targets.Produced.all_dirs_seq targets
  |> Fiber.sequential_iter_seq ~f:(fun dir -> remove_stale_files_and_subdirectories ~dir)
;;
