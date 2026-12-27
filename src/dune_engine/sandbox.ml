open Import
open Stdune.Action_types

let sandbox_dir = Path.Build.relative Path.Build.root ".sandbox"
let max_live_sandboxes = 250
let live_sandbox_throttle = lazy (Fiber.Throttle.create max_live_sandboxes)

let with_live_sandbox_slot ~cancellation ~f =
  Scheduler.with_throttle ?cancellation (Lazy.force live_sandbox_throttle) ~size:1 ~f
;;

let maybe_async f =
  (* It would be nice to do this check only once and return a function, but the
     type of this function would need to be polymorphic which is forbidden by the
     relaxed value restriction. *)
  match Config.(get background_sandboxes) with
  | `Disabled ->
    let start = Time.now () in
    f ();
    let finish = Time.now () in
    Fiber.return (start, finish, None)
  | `Enabled ->
    let queue_start = Time.now () in
    let open Fiber.O in
    let+ start, finish =
      Scheduler.async_exn (fun () ->
        let start = Time.now () in
        f ();
        let finish = Time.now () in
        start, finish)
    in
    start, finish, Some (Time.diff start queue_start)
;;

let init =
  let init =
    lazy
      (let dir = Path.build sandbox_dir in
       Path.mkdir_p (Path.relative dir ".hg");
       (* We create an empty [.git] file to prevent git from escaping the
          sandbox. It will choke on this empty .git and report an error about
          its format being invalid. *)
       Io.write_file_exn (Path.relative dir ".git") "";
       (* We create a [.hg/requires] file to prevent hg from escaping the
          sandbox. It will complain that "Escaping the Dune sandbox" is an
          unknown feature. *)
       Io.write_file_exn (Path.relative dir ".hg/requires") "Escaping the Dune sandbox")
  in
  fun () -> Lazy.force init
;;

type snapshot = [ `Dir | `File of Stat.t ] Path.Map.t

type state =
  | Active
  | Extracted
  | Destroyed

type real =
  { dir : Path.Build.t
  ; mutable snapshot : snapshot option
  ; corrections : Corrections.t
  ; mode : Sandbox_mode.some
  ; mutable deps : Path.Set.t
  ; unstaged_deps : Path.Set.t
  ; mutex : Fiber.Mutex.t
  ; loc : Loc.t
  ; mutable state : state
  }

type t =
  | Sandboxed of real
  | No_sandbox of { targets : Targets.Validated.t }

let root = function
  | Sandboxed { dir; _ } -> Some (Path.build dir)
  | No_sandbox _ -> None
;;

let map_real_path t p = Path.Build.append t.dir p

let map_path t p =
  match t with
  | Sandboxed t ->
    (match t.state with
     | Active | Extracted -> map_real_path t p
     | Destroyed ->
       Code_error.raise
         "Sandbox.map_path called on destroyed sandbox"
         [ "dir", Path.Build.to_dyn t.dir ])
  | No_sandbox _ -> p
;;

let link_function ~(mode : Sandbox_mode.some) =
  let win32_error mode =
    let mode = Sandbox_mode.to_string (Some mode) in
    User_error.raise
      [ Pp.textf
          "Sandboxing mode %s is not supported on Windows. Use copy or hardlink instead."
          mode
      ]
  in
  let chmod_file = Permissions.add Permissions.write in
  let chmod_dir p =
    Permissions.add Permissions.execute p |> Permissions.add Permissions.write
  in
  let raise_other_kind ~src kind =
    User_error.raise
      ~hints:
        [ Pp.text "Re-run Dune to delete the stale artifact, or manually delete this file"
        ]
      [ Pp.textf
          "Failed to sandbox file %s of kind %S"
          (Path.to_string_maybe_quoted src)
          (File_kind.to_string_hum kind)
      ]
  in
  let resolve_symlink_kind ~src =
    match Unix.stat (Path.to_string src) with
    | { Unix.st_kind; _ } -> Some st_kind
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
      User_error.raise
        ~hints:
          [ Pp.text
              "Re-run Dune to delete the stale artifact, or manually delete this file"
          ]
        [ Pp.textf
            "Failed to sandbox file %s because it is a broken symbolic link"
            (Path.to_string_maybe_quoted src)
        ]
  in
  let link_file =
    match mode with
    | Hardlink -> Io.portable_hardlink ~overwrite:false
    | Copy | Patch_back_source_tree ->
      (* We need to let the action modify its dependencies, so we copy
         dependencies and make them writable. *)
      fun ~src ~dst -> Io.copy_file_exn ~overwrite:false ~chmod:chmod_file ~src ~dst ()
    | Symlink ->
      (match Sys.win32 with
       | true -> win32_error mode
       | false -> Io.portable_symlink ~overwrite:false)
  in
  let mkdir_with_perms ~src ~dst =
    let perms =
      (Unix.stat (Path.to_string src)).st_perm |> Permissions.Mode.of_int |> chmod_dir
    in
    Path.mkdir_p ~perms dst
  in
  let link_recursively ~src ~dst =
    Tree_traversal.traverse
      ~src
      ~dst
      ~on_file:link_file
      ~mkdir:mkdir_with_perms
      ~on_unsupported:raise_other_kind
      ~on_symlink:(`Call resolve_symlink_kind)
      ()
  in
  Staged.stage
    (match mode with
     | Patch_back_source_tree ->
       (* CR-someday: this doesn't work with directory targets *)
       fun src dst -> link_file ~src ~dst
     | Copy | Symlink | Hardlink -> fun src dst -> link_recursively ~src ~dst)
;;

let create_dir t dir =
  Path.mkdir_p (Path.build (map_real_path t dir));
  t.snapshot
  <- Option.map t.snapshot ~f:(fun snapshot ->
       let rec loop snapshot dir =
         match Path.Build.parent dir with
         | None -> snapshot
         | Some parent ->
           let path = Path.build (map_real_path t dir) in
           if Path.Map.mem snapshot path
           then snapshot
           else loop (Path.Map.set snapshot path `Dir) parent
       in
       loop snapshot dir)
;;

let create_dirs t dirs = Path.Build.Set.iter dirs ~f:(fun dir -> create_dir t dir)

let rec is_covered paths path =
  Path.Set.mem paths path
  ||
  match Path.parent path with
  | None -> false
  | Some parent -> is_covered paths parent
;;

let map_dep_path t p =
  match t with
  | No_sandbox _ -> p
  | Sandboxed t ->
    (match t.state with
     | Destroyed ->
       Code_error.raise
         "Sandbox.map_dep_path called on destroyed sandbox"
         [ "dir", Path.Build.to_dyn t.dir ]
     | Active | Extracted ->
       let path = Path.build p in
       if
         (not (Path.Set.is_empty t.unstaged_deps))
         && is_covered t.unstaged_deps path
         && not (is_covered t.deps path)
       then p
       else map_real_path t p)
;;

let link_deps t ~deps =
  let link = Staged.unstage (link_function ~mode:t.mode) in
  Path.Set.iter deps ~f:(fun path ->
    match Path.as_in_build_dir path with
    | None ->
      (* This can actually raise if we try to sandbox the "copy from source
         dir" rules. There is no reason to do that though. *)
      if Path.is_in_source_tree path
      then
        Code_error.raise
          "Action depends on source tree. All actions should depend on the copies in the \
           build directory instead."
          [ "path", Path.to_dyn path ]
    | Some p ->
      (match Path.parent path with
       | Some parent when is_covered deps parent -> ()
       | None | Some _ -> link path (Path.build (map_real_path t p))))
;;

let unlinked_deps t deps =
  let rec loop path acc =
    if is_covered t.deps path || is_covered acc path
    then acc
    else (
      match Path.as_in_build_dir path with
      | Some p
        when Fpath.is_directory (Path.Build.to_string (map_real_path t p))
             && Fpath.is_directory (Path.to_string path) ->
        (match Path.Untracked.readdir_unsorted path with
         | Error error -> Unix_error.Detailed.raise error
         | Ok files ->
           List.fold_left files ~init:acc ~f:(fun acc name ->
             loop (Path.relative_fname path name) acc))
      | _ -> Path.Set.add acc path)
  in
  Path.Set.fold deps ~init:Path.Set.empty ~f:loop
;;

let add_deps t facts ~expand_aliases =
  match t with
  | No_sandbox _ -> Fiber.return ()
  | Sandboxed t ->
    let { Dep.Facts.For_sandboxing.staged = deps; dirs; unstaged = _ } =
      Dep.Facts.for_sandboxing facts ~expand_aliases
    in
    Fiber.Mutex.with_lock t.mutex ~f:(fun () ->
      match t.state with
      | Extracted | Destroyed ->
        Code_error.raise
          "Sandbox.add_deps called on non-active sandbox"
          [ "dir", Path.Build.to_dyn t.dir ]
      | Active ->
        let open Fiber.O in
        let+ (_ : Time.t * Time.t * Time.Span.t option) =
          maybe_async (fun () ->
            create_dirs t dirs;
            let unlinked = unlinked_deps t deps in
            link_deps t ~deps:unlinked;
            t.snapshot
            <- Option.map t.snapshot ~f:(fun snapshot ->
                 Path.Set.fold unlinked ~init:snapshot ~f:(fun path snapshot ->
                   match Path.as_in_build_dir path with
                   | None -> snapshot
                   | Some p ->
                     let dst = Path.build (map_real_path t p) in
                     Path.Map.set snapshot dst (`File (Stat.stat (Path.to_string dst)))));
            t.deps <- Path.Set.union t.deps deps)
        in
        ())
;;

let snapshot t =
  let root = Path.build t.dir in
  let start = Time.now () in
  let snapshot =
    Fpath.traverse
      ~dir:(Path.to_string root)
      ~init:Path.Map.empty
      ~on_dir:(fun ~dir fname acc ->
        let path = Path.relative_fname (Path.relative root dir) fname in
        Path.Map.add_exn acc path `Dir)
      ~on_file:(fun ~dir fname acc ->
        let p = Path.relative_fname (Path.relative root dir) fname in
        let stats = Stat.stat (Path.to_string p) in
        Path.Map.add_exn acc p (`File stats))
      ~on_other:`Ignore
      ~on_symlink:`Ignore
      ()
  in
  let stop = Time.now () in
  Dune_trace.emit ~buffered:true Sandbox (fun () ->
    Dune_trace.Event.sandbox `Snapshot ~start ~stop ~queued:None t.loc ~dir:t.dir);
  snapshot
;;

let find_corrected_files (t : real) ~deps =
  (* CR-someday rgrinberg: fuse this step with deletion *)
  let start = Time.now () in
  let corrected =
    Fpath.traverse
      ~dir:(Path.Build.to_string t.dir)
      ~init:[]
      ~on_dir:(fun ~dir:_ _ acc -> acc)
      ~enter_dir:(fun ~dir:_ fname ->
        let fname = Filename.to_string fname in
        (* We don't want to traverse the corrections produced by a nested dune *)
        not (String.equal fname ".sandbox" || String.equal fname "_build"))
      ~on_file:(fun ~dir fname acc ->
        match
          let path = Path.Build.relative_fname (Path.Build.relative t.dir dir) fname in
          if
            let extension = Filename.extension fname in
            Filename.Extension.Or_empty.check extension Filename.Extension.corrected
            &&
            let (_ : Path.Build.t option), path = Path.Build.split_sandbox_root path in
            (* Dependencies cannot be corrections *)
            not (is_covered deps (Path.build path))
          then Some path
          else None
        with
        | None -> acc
        | Some path -> path :: acc)
      ~on_other:`Ignore
      ~on_symlink:`Ignore
      ()
  in
  let stop = Time.now () in
  Dune_trace.emit ~buffered:true Sandbox (fun () ->
    Dune_trace.Event.sandbox `Corrected ~start ~stop ~queued:None t.loc ~dir:t.dir);
  corrected
;;

let build_path_without_corrected_suffix path =
  let basename = Path.Build.basename path in
  let extension = Filename.extension basename in
  assert (Filename.Extension.Or_empty.check extension Filename.Extension.corrected);
  let basename = Filename.remove_extension basename in
  let parent = Path.Build.parent_exn path in
  Path.Build.relative_fname parent basename
;;

let register_corrected_file_promotions t ~deps =
  find_corrected_files t ~deps
  |> Fiber.parallel_iter ~f:(fun file2 ->
    let (_ : Path.Build.t option), file2_without_sandbox =
      Path.Build.split_sandbox_root file2
    in
    let file1 = build_path_without_corrected_suffix file2_without_sandbox |> Path.build in
    Diff_action.exec
      ~sandbox:None
      ~patch_back:(Some (Path.build t.dir))
      t.loc
      { Diff.file1; file2; optional = false; mode = Text; directory_diffs = false })
;;

let create_real
      ~mode
      (corrections : Corrections.t)
      ~rule_loc
      ~dirs
      ~deps
      ~unstaged_deps
      ~rule_dir
      ~rule_digest
  =
  init ();
  let sandbox_dir =
    let sandbox_suffix = rule_digest |> Digest.to_string in
    Path.Build.relative sandbox_dir sandbox_suffix
  in
  let t =
    { dir = sandbox_dir
    ; snapshot = None
    ; deps
    ; unstaged_deps
    ; mutex = Fiber.Mutex.create ()
    ; mode
    ; loc = rule_loc
    ; corrections
    ; state = Active
    }
  in
  let open Fiber.O in
  let+ start, stop, queued =
    maybe_async (fun () ->
      Path.rm_rf (Path.build sandbox_dir);
      create_dir t rule_dir;
      create_dirs t dirs;
      link_deps t ~deps)
  in
  Dune_trace.emit ~buffered:true Sandbox (fun () ->
    Dune_trace.Event.sandbox `Create ~start ~stop ~queued t.loc ~dir:t.dir);
  (match corrections, mode with
   | Ignore, Patch_back_source_tree -> t.snapshot <- Some (snapshot t)
   | Produce, Patch_back_source_tree ->
     Code_error.raise "a patch back sandboxed rule may not produce corrections" []
   | _, (Symlink | Copy | Hardlink) -> ());
  t
;;

(* Same as [rename] except that if the source doesn't exist we delete the
   destination *)
let rename_optional_file ~src ~dst =
  let src = Path.Build.to_string src in
  let dst = Path.Build.to_string dst in
  match Unix.rename src dst with
  | () -> ()
  | exception Unix.Unix_error ((ENOENT | ENOTDIR), _, _) ->
    (match Unix.unlink dst with
     | exception Unix.Unix_error (ENOENT, _, _) -> ()
     | () -> ())
;;

let register_snapshot_promotion t (targets : Targets.Validated.t) ~old_snapshot =
  let new_snapshot = snapshot t in
  (* Same as promotion: make the file writable when copying to the source
     tree. *)
  let in_source_tree p =
    Path.extract_build_context_dir_maybe_sandboxed p |> Option.value_exn |> snd
  in
  let diffs = ref [] in
  let add_copy_file p = diffs := p :: !diffs in
  let deletes = ref [] in
  let add_delete what file = deletes := (what, in_source_tree file) :: !deletes in
  let target_root_in_sandbox = map_real_path t targets.root in
  let () =
    Path.Map.iter2 old_snapshot new_snapshot ~f:(fun p before after ->
      if
        not
          (let dir = Path.as_in_build_dir_exn (Path.parent_exn p) in
           Path.Build.equal dir target_root_in_sandbox
           &&
           let basename = Path.basename p in
           Filename.Set.mem targets.files basename
           || Filename.Set.mem targets.dirs basename)
      then (
        match before, after with
        | None, None -> assert false
        | None, Some (`File _) -> add_copy_file p
        | Some (`File _), None -> add_delete `File p
        | Some `Dir, None -> add_delete `Directory p
        | Some `Dir, Some `Dir -> ()
        | None, Some `Dir ->
          (* We don't create empty dirs and rely on the traversal of this dir to
           create the underlying files. Mayb e we should try harder *)
          ()
        | Some (`File _), Some `Dir ->
          (* We are going to traverse the target directory here, but we should
           really treat this as a deletion *)
          ()
        | Some `Dir, Some (`File _) -> add_copy_file p
        | Some (`File before), Some (`File after) ->
          (match Stat.compare before after with
           | Eq -> ()
           | Lt | Gt -> add_copy_file p)))
  in
  Fiber.fork_and_join_unit
    (fun () ->
       Fiber.parallel_iter !diffs ~f:(fun path ->
         let source = Path.drop_optional_sandbox_root path in
         Diff_action.exec
           ~sandbox:None
           ~patch_back:(Some (Path.build t.dir))
           t.loc
           { Diff.file1 = source
           ; file2 = Path.as_in_build_dir_exn path
           ; optional = true
           ; mode = Text
           ; directory_diffs = true
           }))
    (fun () ->
       Fiber.parallel_iter !deletes ~f:(fun (what, path) ->
         Diff_promotion.register_delete what path;
         let what =
           match what with
           | `File -> "File"
           | `Directory -> "Directory"
         in
         User_error.raise
           [ Pp.textf
               "%s %s should be deleted"
               what
               (Path.Source.to_string_maybe_quoted path)
           ]))
;;

let hint_delete_dir =
  [ Pp.text
      "delete this file manually or check the permissions of the parent directory of \
       this file"
  ]
;;

let move_real_targets_to_build_dir t ~skip_files ~(targets : Targets.Validated.t)
  : unit Fiber.t
  =
  match t.state with
  | Extracted | Destroyed ->
    Code_error.raise
      "Sandbox.move_targets_to_build_dir called on non-active sandbox"
      [ "dir", Path.Build.to_dyn t.dir ]
  | Active ->
    t.state <- Extracted;
    let open Fiber.O in
    let start = Time.now () in
    let* () =
      match t.corrections with
      | Ignore -> Fiber.return ()
      | Produce -> register_corrected_file_promotions t ~deps:t.deps
    in
    let+ () =
      match t.snapshot with
      | None -> Fiber.return ()
      | Some old_snapshot -> register_snapshot_promotion t targets ~old_snapshot
    in
    let () =
      Targets.Validated.iter
        targets
        ~file:(fun target ->
          if not (Path.Build.Set.mem skip_files target)
          then rename_optional_file ~src:(map_real_path t target) ~dst:target)
        ~dir:(fun target ->
          let src_dir = map_real_path t target in
          (match Path.Untracked.stat (Path.build target) with
           | Error (Unix.ENOENT, _, _) -> ()
           | Error e ->
             User_error.raise
               ~hints:hint_delete_dir
               [ Pp.textf "unable to stat %s" (Path.Build.to_string_maybe_quoted target)
               ; Pp.text "reason:"
               ; Pp.text (Unix_error.Detailed.to_string_hum e)
               ]
           | Ok { Unix.st_kind; _ } ->
             (* We clean up all targets (including directory targets) before
                running an action, so this branch should be unreachable unless
                the rule somehow escaped the sandbox *)
             User_error.raise
               ~hints:hint_delete_dir
               [ Pp.textf
                   "Target %s of kind %S already exists in the build directory"
                   (Path.Build.to_string_maybe_quoted target)
                   (File_kind.to_string_hum st_kind)
               ]);
          if Fpath.exists (Path.Build.to_string src_dir)
          then Unix.rename (Path.Build.to_string src_dir) (Path.Build.to_string target))
    in
    let stop = Time.now () in
    Dune_trace.emit ~buffered:true Sandbox (fun () ->
      Dune_trace.Event.sandbox `Extract ~start ~stop ~queued:None t.loc ~dir:t.dir)
;;

let move_targets_to_build_dir t ~skip_files ~(targets : Targets.Validated.t) =
  match t with
  | No_sandbox _ -> Fiber.return ()
  | Sandboxed t -> move_real_targets_to_build_dir t ~skip_files ~targets
;;

let failed_to_delete_sandbox dir reason =
  User_error.raise
    [ Pp.textf "failed to delete sandbox in %s" (Path.Build.to_string_maybe_quoted dir)
    ; User_error.reason reason
    ]
;;

let destroy = function
  | No_sandbox { targets } ->
    Targets.Validated.iter
      targets
      ~file:(fun path -> Path.Build.to_string path |> Fpath.unlink_no_err)
      ~dir:(fun path -> Path.rm_rf ~chmod:true (Path.build path));
    Fiber.return ()
  | Sandboxed t ->
    (match t.state with
     | Destroyed -> Fiber.return ()
     | Active | Extracted ->
       t.state <- Destroyed;
       let open Fiber.O in
       let+ start, stop, queued =
         maybe_async (fun () ->
           try Path.rm_rf ~chmod:true (Path.build t.dir) with
           | Sys_error e -> failed_to_delete_sandbox t.dir (Pp.verbatim e)
           | Unix.Unix_error (error, syscall, arg) ->
             failed_to_delete_sandbox
               t.dir
               (Unix_error.Detailed.pp (Unix_error.Detailed.create error ~syscall ~arg)))
       in
       Dune_trace.emit ~buffered:true Sandbox (fun () ->
         Dune_trace.Event.sandbox `Destroy ~start ~stop ~queued t.loc ~dir:t.dir))
;;

let with_
      ~mode
      ~cancellation
      corrections
      ~rule_loc
      ~dirs
      ~deps
      ~unstaged_deps
      ~rule_dir
      ~rule_digest
      ~targets
      ~f
  =
  match mode with
  | None ->
    let open Fiber.O in
    let sandbox = No_sandbox { targets } in
    Fiber.collect_errors (fun () -> f sandbox)
    >>= (function
     | Ok result -> Fiber.return result
     | Error errors ->
       let* cleanup = Fiber.collect_errors (fun () -> destroy sandbox) in
       Fiber.reraise_all
         (match cleanup with
          | Ok () -> errors
          | Error cleanup_errors -> errors @ cleanup_errors))
  | Some mode ->
    with_live_sandbox_slot ~cancellation ~f:(fun () ->
      let open Fiber.O in
      let* sandbox =
        create_real
          ~mode
          corrections
          ~rule_loc
          ~dirs
          ~deps
          ~unstaged_deps
          ~rule_dir
          ~rule_digest
      in
      let sandbox = Sandboxed sandbox in
      (* CR-someday rgrinberg: Dynamic actions may discover dependencies
         while this slot is held. If all sandbox slots are held by such
         actions, sandboxed rules for the discovered dependencies cannot start.
      *)
      Fiber.finalize ~finally:(fun () -> destroy sandbox) (fun () -> f sandbox))
;;
