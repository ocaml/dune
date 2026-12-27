open Import

let staging_area = Path.Build.relative Path.Build.root ".promotion-staging"

module File = struct
  type t =
    { src : Path.Build.t
    ; staging : Path.Build.t option
    ; dst : Path.Source.t
    }

  (* CR-soon rgrinberg: rename either this accessor or the function *)
  let source t = t.dst
  let correction_file { src; staging; _ } = Path.build (Option.value staging ~default:src)

  let compare { src; staging; dst } t =
    let open Ordering.O in
    let= () = Path.Build.compare src t.src in
    let= () = Option.compare Path.Build.compare staging t.staging in
    let= () = Path.Source.compare dst t.dst in
    Eq
  ;;

  let in_staging_area source = Path.Build.append_source staging_area source

  let repr =
    Repr.record
      "promotion-file"
      [ Repr.field "src" Path.Build.repr ~get:(fun t -> t.src)
      ; Repr.field "staging" (Repr.option Path.Build.repr) ~get:(fun t -> t.staging)
      ; Repr.field "dst" Path.Source.repr ~get:(fun t -> t.dst)
      ]
  ;;

  let do_promote ~correction_file ~dst =
    (match Fpath.unlink (Path.Source.to_string dst) with
     | Success | Does_not_exist -> ()
     | Is_a_directory -> Path.rm_rf (Path.source dst)
     | Error e ->
       User_error.raise
         [ Pp.textf
             "Error promoting %s to %s"
             (Path.to_string correction_file)
             (Path.Source.to_string dst)
         ; Exn.pp e
         ]);
    let chmod = Permissions.add Permissions.write in
    Path.mkdir_p (Path.source (Path.Source.parent_exn dst));
    match
      Io.copy_file ~overwrite:true ~chmod ~src:correction_file ~dst:(Path.source dst) ()
    with
    | Ok () -> ()
    | Error err ->
      let reason =
        match err with
        | `Src_missing -> Pp.text "source file does not exist"
        | `Src_is_a_dir -> Pp.text "source is a directory"
        | `Dst_is_a_dir -> Pp.text "destination is a directory"
        | `Src_error exn | `Other exn -> Exn.pp exn
      in
      User_error.raise
        [ Pp.textf "failed to promote %s" (Path.Source.to_string dst); reason ]
  ;;

  let promote ({ src; staging; dst } as file) =
    let correction_file = correction_file file in
    let correction_exists = Fpath.exists (Path.to_string correction_file) in
    Console.print
      [ Pp.box
          ~indent:2
          (if correction_exists
           then
             Pp.textf
               "Promoting %s to %s."
               (Path.to_string_maybe_quoted (Path.build src))
               (Path.Source.to_string_maybe_quoted dst)
           else
             Pp.textf
               "%S Skipping promotion of %s to %s as the %s is missing."
               (Path.to_string correction_file)
               (Path.to_string_maybe_quoted (Path.build src))
               (Path.Source.to_string_maybe_quoted dst)
               (match staging with
                | None -> "file"
                | Some staging ->
                  Format.sprintf
                    "staging file (%s)"
                    (Path.to_string_maybe_quoted (Path.build staging))))
      ];
    if correction_exists then do_promote ~correction_file ~dst
  ;;
end

type what =
  [ `File
  | `Directory
  ]

let what_repr =
  Repr.variant
    "promotion-what"
    [ Repr.case0 "File" ~test:(function
        | `File -> true
        | `Directory -> false)
    ; Repr.case0 "Directory" ~test:(function
        | `Directory -> true
        | `File -> false)
    ]
;;

type op =
  | File of File.t
  | Create_directory of Path.Source.t
  | Delete of what * Path.Source.t

let op_repr =
  Repr.variant
    "promotion-op"
    [ Repr.case "File" File.repr ~proj:(function
        | File f -> Some f
        | _ -> None)
    ; Repr.case "Create_directory" Path.Source.repr ~proj:(function
        | Create_directory p -> Some p
        | _ -> None)
    ; Repr.case "Delete" (Repr.pair what_repr Path.Source.repr) ~proj:(function
        | Delete (what, p) -> Some (what, p)
        | _ -> None)
    ]
;;

type db = op list

let db : db ref = ref []
let clear_cache () = db := []
let has_pending () = not (List.is_empty !db)
let collector : op list ref option Fiber.Var.t = Fiber.Var.create None

module Exn_table = Stdlib.Ephemeron.K1.Make (struct
    type t = exn

    let equal = phys_equal
    let hash = Poly.hash
  end)

let exn_promotions : op list Exn_table.t = Exn_table.create 16

let collect f =
  let ops = ref [] in
  Fiber.Var.set collector (Some ops) (fun () ->
    let open Fiber.O in
    let+ res = f () in
    res, List.rev !ops)
;;

let add_ops ops = db := List.rev_append ops !db

let attach_to_exn exn ops =
  match ops with
  | [] -> ()
  | _ :: _ -> Exn_table.replace exn_promotions exn ops
;;

let replay_exn exn =
  match Exn_table.find_opt exn_promotions exn with
  | None -> ()
  | Some ops -> add_ops ops
;;

let record_op op =
  let open Fiber.O in
  Fiber.Var.get collector
  >>| function
  | Some ops -> ops := op :: !ops
  | None -> db := op :: !db
;;

let register_intermediate how ~source_file ~correction_file =
  let src = snd (Path.Build.split_sandbox_root correction_file) in
  Dune_trace.emit Promote (fun () ->
    Dune_trace.Event.Promote.register `Staged src source_file);
  let staging = File.in_staging_area source_file in
  let staging_dir = Path.Build.parent_exn staging in
  let mkdir_p () = Fpath.mkdir_p_strict (Path.Build.to_string staging_dir) in
  (match
     match mkdir_p () with
     | `Not_a_dir ->
       Path.rm_rf (Path.build staging_dir);
       mkdir_p ()
     | x -> x
   with
   | `Already_exists | `Created -> ()
   | `Not_a_dir ->
     Code_error.raise "dir was deleted" [ "staging_dir", Path.Build.to_dyn staging_dir ]);
  Path.rm_rf (Path.build staging);
  (match how with
   | `Move ->
     Unix.rename (Path.Build.to_string correction_file) (Path.Build.to_string staging)
   | `Copy ->
     Io.copy_file_exn
       ~overwrite:true
       ~chmod:Permissions.(add write)
       ~src:(Path.build correction_file)
       ~dst:(Path.build staging)
       ());
  record_op (File { src; staging = Some staging; dst = source_file })
;;

module P = Persistent.Make (struct
    type t = db

    let name = "TO-PROMOTE"
    let sharing = true
    let version = 6
    let repr = Repr.list op_repr
  end)

let db_file = Path.relative Path.build_dir ".to-promote"

let dump_db (db : db) =
  if Path.build_dir_exists ()
  then (
    match db with
    | [] ->
      if Fpath.exists (Path.to_string db_file)
      then Fpath.unlink_no_err (Path.to_string db_file)
    | l -> P.dump db_file l)
;;

let load_db () = Option.value ~default:[] (P.load db_file)

let compare_what a b =
  match a, b with
  | `File, `File | `Directory, `Directory -> Eq
  | `File, `Directory -> Lt
  | `Directory, `File -> Gt
;;

let compare_op a b =
  let open Ordering.O in
  match a, b with
  | File a, File b -> File.compare a b
  | File _, _ -> Lt
  | _, File _ -> Gt
  | Create_directory a, Create_directory b -> Path.Source.compare a b
  | Create_directory _, _ -> Lt
  | _, Create_directory _ -> Gt
  | Delete (what_a, path_a), Delete (what_b, path_b) ->
    let= () = compare_what what_a what_b in
    Path.Source.compare path_a path_b
;;

let group_by_targets db =
  Path.Source.Map.of_list_multi_map db ~f:(fun op ->
    match op with
    | Create_directory p -> p, op
    | Delete (_, f) -> f, op
    | File { File.src = _; staging = _; dst } -> dst, op)
  (* Sort the list of possible sources for deterministic behavior *)
  |> Path.Source.Map.map ~f:(List.sort ~compare:compare_op)
;;

let create_directory dst =
  let path = Path.source dst in
  match Path.Untracked.stat path with
  | Ok { Unix.st_kind = S_DIR; _ } -> ()
  | Error (ENOENT, _, _) -> Path.mkdir_p path
  | Ok _ ->
    (match Fpath.unlink (Path.Source.to_string dst) with
     | Success | Does_not_exist -> ()
     | Is_a_directory -> assert false
     | Error e ->
       User_error.raise
         [ Pp.textf "failed to create directory %s" (Path.Source.to_string dst)
         ; Exn.pp e
         ]);
    Path.mkdir_p path
  | Error e ->
    User_error.raise
      [ Pp.textf "failed to create directory %s" (Path.Source.to_string dst)
      ; Unix_error.Detailed.pp_reason e
      ]
;;

let promote_one dst srcs =
  let ignored others =
    List.iter others ~f:(fun op ->
      let path =
        match op with
        | File f -> Path.build f.src
        | Create_directory _ | Delete _ -> Path.source dst
      in
      Console.print
        [ Pp.textf " -> ignored %s." (Path.to_string_maybe_quoted path); Pp.space ])
  in
  match srcs with
  | [] -> Code_error.raise "Diff_promotion.promote_one: empty op list" []
  | (File f as op) :: others ->
    (* We used to remove promoted files from the digest cache, to force Dune
       to redigest them on the next run. We did this because on OSX [mtime] is
       not precise enough and if a file is modified and promoted quickly, it
       looked like it hadn't changed even though it might have.

       aalekseyev: This is probably unnecessary now, depending on when
       [do_promote] runs (before or after [invalidate_cached_timestamps]).

       amokhov: I removed this logic. In the current state of the world, files
       in the build directory should be redigested automatically (plus we do
       not promote into the build directory anyway), and source digests should
       be correctly invalidated via [fs_memo]. If that doesn't happen, we
       should fix [fs_memo] instead of manually resetting the caches here. *)
    File.promote f;
    ignored (List.filter others ~f:(fun other -> not (compare_op other op = Eq)))
  | Create_directory _ :: others ->
    create_directory dst;
    ignored
      (List.filter others ~f:(function
         | Create_directory _ -> false
         | _ -> true))
  | Delete (`File, _) :: others ->
    Fpath.unlink_exn (Path.Source.to_string dst);
    ignored others
  | Delete (`Directory, _) :: others ->
    Fpath.rm_rf (Path.Source.to_string dst);
    ignored others
;;

let do_promote_all db = group_by_targets db |> Path.Source.Map.iteri ~f:promote_one

let do_promote_exact by_targets files =
  let by_targets, missing =
    Path.Source.Set.fold files ~init:(by_targets, []) ~f:(fun fn (map, missing) ->
      match Path.Source.Map.find map fn with
      | None -> map, fn :: missing
      | Some srcs ->
        promote_one fn srcs;
        Path.Source.Map.remove map fn, missing)
  in
  let remaining =
    Path.Source.Map.to_list by_targets |> List.concat_map ~f:(fun (_dst, ops) -> ops)
  in
  (* [group_by_targets] will sort all files, but the [fold] above reverses
     the list of missing files. Here we re-reverse it so it is sorted.
     CR-someday ElectreAAS: get rid of the fragile reversals and set
     conversions to do everything in one pass. *)
  let sorted_missing = List.rev missing in
  remaining, sorted_missing
;;

let do_promote_by_prefix by_targets files =
  let remaining, matched =
    Path.Source.Map.foldi
      by_targets
      ~init:([], Path.Source.Set.empty)
      ~f:(fun dst srcs (remaining, matched) ->
        let files =
          Path.Source.Set.filter files ~f:(fun requested ->
            Path.Source.is_descendant ~of_:requested dst)
        in
        if Path.Source.Set.is_empty files
        then srcs :: remaining, matched
        else (
          promote_one dst srcs;
          let matched = Path.Source.Set.union files matched in
          remaining, matched))
  in
  let remaining = List.rev remaining |> List.concat in
  let missing = Path.Source.Set.diff files matched |> Path.Source.Set.to_list in
  remaining, missing
;;

let do_promote_these ~(matching : Dune_rpc.Promote_targets.Matching.t) db files =
  (match matching with
   | Exact -> do_promote_exact
   | Prefix -> do_promote_by_prefix)
    (group_by_targets db)
    (Path.Source.Set.of_list files)
;;

let do_promote ~matching db = function
  | Files_to_promote.All ->
    do_promote_all db;
    [], []
  | These files -> do_promote_these ~matching db files
;;

let finalize () =
  let db =
    match !Clflags.promote with
    | Some Automatically ->
      do_promote_all !db;
      []
    | Some Never | None -> !db
  in
  dump_db db
;;

(* Returns the list of files that were in [files_to_promote]
   but not present in the promotion database. *)
let promote_files_registered_in_last_run ~matching files_to_promote =
  let using_current_run_db = has_pending () in
  let db_to_promote = if using_current_run_db then !db else load_db () in
  let remaining, missing = do_promote ~matching db_to_promote files_to_promote in
  if using_current_run_db then db := remaining else dump_db remaining;
  missing
;;

type all =
  { present : File.t list
  ; missing : Path.Source.t list
  }

(** [partition_db db files_to_promote] splits [files_to_promote] into two lists
    - The files present in [db] as actual [File.t]s.
    - The files absent from [db] as [Path]s. *)
let partition_db (db : db) files_to_promote =
  let db =
    (* CR-soon rgrinberg: communicate deletions and directory creation to the user *)
    List.filter_map db ~f:(function
      | File f -> Some f
      | Create_directory _ | Delete _ -> None)
  in
  let present, missing =
    match files_to_promote with
    | Files_to_promote.All -> db, []
    | These paths ->
      List.partition_map paths ~f:(fun path ->
        match List.find db ~f:(fun (f : File.t) -> Path.Source.equal f.dst path) with
        | Some file -> Left file
        | None -> Right path)
  in
  { present; missing }
;;

let register_delete what src = record_op (Delete (what, src))
let register_create_directory src = record_op (Create_directory src)

let select_op = function
  | [] -> Code_error.raise "Diff_promotion.select_op: empty op list" []
  | op :: _ -> op
;;

let pending () =
  let current = if has_pending () then !db else load_db () in
  group_by_targets current
  |> Path.Source.Map.to_list_map ~f:(fun _dst srcs -> select_op srcs)
;;
