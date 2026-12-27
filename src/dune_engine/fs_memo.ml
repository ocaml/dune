open Import
open Memo.O
module Digest_result = Dune_digest.Digest_result

module Dir_contents = struct
  type t = Workspace_cache.Dir_contents.t =
    { files : Filename.Array.Set.t
    ; dirs : Filename.Array.Set.t
    ; rest : File_kind.t Filename.Array.Map.t
    }

  let to_list { files; dirs; rest } =
    Filename.Array.Set.to_list_map files ~f:(fun filename -> filename, File_kind.S_REG)
    @ Filename.Array.Set.to_list_map dirs ~f:(fun filename -> filename, File_kind.S_DIR)
    @ Filename.Array.Map.to_list rest
  ;;

  let iter { files; dirs; rest } ~f =
    Filename.Array.Set.iter files ~f:(fun filename -> f filename File_kind.S_REG);
    Filename.Array.Set.iter dirs ~f:(fun filename -> f filename File_kind.S_DIR);
    Filename.Array.Map.iteri rest ~f
  ;;

  let of_list entries =
    let files, dirs, rest =
      List.fold_left
        entries
        ~init:([], [], [])
        ~f:(fun (files, dirs, rest) (filename, (kind : File_kind.t)) ->
          match kind with
          | S_REG -> filename :: files, dirs, rest
          | S_DIR -> files, filename :: dirs, rest
          | _ -> files, dirs, (filename, kind) :: rest)
    in
    { Workspace_cache.Dir_contents.files = Filename.Array.Set.of_list files
    ; dirs = Filename.Array.Set.of_list dirs
    ; rest = Filename.Array.Map.of_list_exn rest
    }
  ;;

  let repr = Repr.view (Repr.list (Repr.pair Filename.repr File_kind.repr)) ~to_:to_list

  let equal
        { files = files_a; dirs = dirs_a; rest = rest_a }
        { files = files_b; dirs = dirs_b; rest = rest_b }
    =
    Filename.Array.Set.equal files_a files_b
    && Filename.Array.Set.equal dirs_a dirs_b
    && Filename.Array.Map.equal rest_a rest_b ~equal:File_kind.equal
  ;;

  let to_dyn = Repr.to_dyn repr
end

module Cached_digest = struct
  module Stats = struct
    type t = Workspace_cache.Fs_memo.Stats.t

    let repr = Workspace_cache.Fs_memo.Stats.repr
    let mtime = Workspace_cache.Fs_memo.Stats.mtime

    let newest_timestamp stats =
      Time.max (mtime stats) (Workspace_cache.Fs_memo.Stats.ctime stats)
    ;;

    let to_dyn = Repr.to_dyn repr

    let of_stat (stat : Stat.t) : t =
      Workspace_cache.Fs_memo.Stats.create
        ~mtime:stat.mtime
        ~ctime:stat.ctime
        ~size:stat.size
        ~perm:stat.perm
        ~dev:stat.dev
        ~ino:stat.ino
    ;;

    let equal_stat t (stat : Stat.t) =
      Workspace_cache.Fs_memo.Stats.equal_fields
        t
        ~mtime:stat.mtime
        ~ctime:stat.ctime
        ~size:stat.size
        ~perm:stat.perm
        ~dev:stat.dev
        ~ino:stat.ino
    ;;

    include Repr.Poly (struct
        type nonrec t = t

        let repr = repr
      end)
  end

  type 'a file = 'a Workspace_cache.Fs_memo.file
  type t = Workspace_cache.Fs_memo.t

  (* CR-someday amokhov: replace this mutable table with a memoized function. This
     will probably require splitting this module in two, for dealing with source
     and target files, respectively. For source files, we receive updates via the
     file-watching API. For target files, we modify the digests ourselves, without
     subscribing for file-watching updates. *)
  let cache =
    lazy
      (let cache = Workspace_cache.fs_memo () in
       if Workspace_cache.loaded_from_disk ()
       then cache.checked_key <- cache.checked_key + 1;
       cache)
  ;;

  let get_current_filesystem_time () =
    let special_path = Path.relative Path.build_dir ".filesystem-clock" in
    Io.write_file_exn special_path "<dummy>";
    (Stat.stat (Path.to_string special_path)).mtime
  ;;

  let wait_for_fs_clock_to_advance () =
    let t = get_current_filesystem_time () in
    while get_current_filesystem_time () <= t do
      (* This is a blocking wait but we don't care too much. This code is only
         used in the test suite. *)
      Unix.sleepf 0.01
    done
  ;;

  let last_verified_now = ref (Time.of_ns 0)
  let verified_max_timestamp = ref (Time.of_ns 0)
  let recent_files : Path.t list ref = ref []
  let recent_dirs : Path.t list ref = ref []
  let recent_source_copies : Path.Build.t list ref = ref []

  let record_timestamp (cache : t) ~recent key ts =
    cache.max_timestamp <- Time.max cache.max_timestamp ts;
    match Time.compare ts !last_verified_now with
    | Lt -> verified_max_timestamp := Time.max !verified_max_timestamp ts
    | Eq | Gt -> recent := key :: !recent
  ;;

  let record_source_file_copy_timestamp (cache : t) dst ts =
    record_timestamp cache ~recent:recent_source_copies dst ts
  ;;

  let delete_very_recent_entries () =
    let cache = Lazy.force cache in
    if !Clflags.wait_for_filesystem_clock then wait_for_fs_clock_to_advance ();
    let now = get_current_filesystem_time () in
    let trace_enabled = Dune_trace.enabled Digest in
    let full_scan () =
      recent_files := [];
      recent_dirs := [];
      recent_source_copies := [];
      let max_timestamp = ref (Time.of_ns 0) in
      let filter (data : _ file) =
        let mtime = Stats.mtime data.stats in
        match Time.compare mtime now with
        | Lt ->
          max_timestamp := Time.max !max_timestamp mtime;
          true
        | Gt | Eq -> false
      in
      (match trace_enabled with
       | false ->
         Path.Table.filter_inplace cache.table ~f:filter;
         Path.Table.filter_inplace cache.dir_contents ~f:filter
       | true ->
         let dropped = ref [] in
         Path.Table.filteri_inplace cache.table ~f:(fun ~key:path ~data ->
           let filter = filter data in
           if not filter then dropped := path :: !dropped;
           filter);
         Path.Table.filteri_inplace cache.dir_contents ~f:(fun ~key:path ~data ->
           let filter = filter data in
           if not filter then dropped := path :: !dropped;
           filter);
         (match !dropped with
          | [] -> ()
          | _ :: _ ->
            Dune_trace.emit ~buffered:true Digest (fun () ->
              Dune_trace.Event.Digest.dropped_stale_mtimes !dropped ~fs_now:now)));
      Workspace_cache.source_file_copies ()
      |> Path.Build.Table.filteri_inplace
           ~f:
             (fun
               ~key:dst
               ~data:
                 ({ Workspace_cache.Source_file_copy.src = _
                  ; src_stats
                  ; dst_stats = _
                  ; dst_digest = _
                  ; generation
                  } as data)
             ->
             if Workspace_cache.is_generation_valid dst ~generation
             then (
               Option.iter src_stats ~f:(fun src_stats ->
                 let timestamp = Stats.newest_timestamp src_stats in
                 match Time.compare timestamp now with
                 | Lt -> max_timestamp := Time.max !max_timestamp timestamp
                 | Eq | Gt ->
                   Workspace_cache.mark_dirty ();
                   data.src_stats <- None);
               true)
             else false);
      last_verified_now := now;
      verified_max_timestamp := !max_timestamp;
      cache.max_timestamp <- !max_timestamp
    in
    (* We can only trust digests with timestamps in the past. We had issues in
       the past with file systems having a slow internal clock, where we cached
       digests too aggressively. *)
    match Time.compare now !last_verified_now with
    | Lt -> full_scan ()
    | Eq | Gt ->
      (match Time.compare cache.max_timestamp now with
       | Lt ->
         recent_files := [];
         recent_dirs := [];
         recent_source_copies := [];
         last_verified_now := now;
         verified_max_timestamp := cache.max_timestamp
       | Eq | Gt ->
         if Time.to_ns !last_verified_now = 0
         then full_scan ()
         else (
           let files = !recent_files in
           let dirs = !recent_dirs in
           let source_copies = !recent_source_copies in
           recent_files := [];
           recent_dirs := [];
           recent_source_copies := [];
           let dropped = ref [] in
           let prune_table table paths =
             List.iter paths ~f:(fun path ->
               match Path.Table.find table path with
               | None -> ()
               | Some (data : _ file) ->
                 let mtime = Stats.mtime data.stats in
                 (match Time.compare mtime now with
                  | Lt -> verified_max_timestamp := Time.max !verified_max_timestamp mtime
                  | Eq | Gt ->
                    Path.Table.remove table path;
                    if trace_enabled then dropped := path :: !dropped))
           in
           prune_table cache.table files;
           prune_table cache.dir_contents dirs;
           (match !dropped with
            | [] -> ()
            | _ :: _ ->
              Dune_trace.emit ~buffered:true Digest (fun () ->
                Dune_trace.Event.Digest.dropped_stale_mtimes !dropped ~fs_now:now));
           let copies = Workspace_cache.source_file_copies () in
           List.iter source_copies ~f:(fun dst ->
             match Path.Build.Table.find copies dst with
             | None -> ()
             | Some
                 ({ Workspace_cache.Source_file_copy.src_stats; generation; _ } as data)
               ->
               if Workspace_cache.is_generation_valid dst ~generation
               then
                 Option.iter src_stats ~f:(fun src_stats ->
                   let timestamp = Stats.newest_timestamp src_stats in
                   match Time.compare timestamp now with
                   | Lt ->
                     verified_max_timestamp := Time.max !verified_max_timestamp timestamp
                   | Eq | Gt ->
                     Workspace_cache.mark_dirty ();
                     data.src_stats <- None)
               else Path.Build.Table.remove copies dst);
           last_verified_now := now;
           cache.max_timestamp <- !verified_max_timestamp))
  ;;

  let () =
    At_exit.at_exit_ignore Workspace_cache.at_exit (fun () ->
      if Workspace_cache.is_dirty () && Path.build_dir_exists ()
      then delete_very_recent_entries ())
  ;;

  let invalidate_cached_timestamps () =
    if Lazy.is_val cache
    then (
      let cache = Lazy.force cache in
      cache.checked_key <- cache.checked_key + 1);
    delete_very_recent_entries ()
  ;;

  let set_max_timestamp (cache : t) ~recent path (stat : Stat.t) =
    record_timestamp cache ~recent path stat.mtime
  ;;

  let set_with_stat (cache : t) ~table ~recent path contents stat =
    Workspace_cache.mark_dirty ();
    set_max_timestamp cache ~recent path stat;
    Path.Table.set
      table
      path
      ({ contents; stats = Stats.of_stat stat; stats_checked = cache.checked_key }
       : _ file)
  ;;

  let digest_path_with_stats path stats =
    Digest_result.path_with_stats ~allow_dirs:true path stats
  ;;

  (* Here we make only one [stat] call on the happy path. *)
  let refresh =
    let refresh_sync stats path =
      (* Note that by the time we reach this point, [stats] may become stale due to
         concurrent processes modifying the [path], so this function can actually
         return [No_such_file] even if the caller managed to obtain the [stats]. *)
      let result = digest_path_with_stats path stats in
      Result.iter result ~f:(fun digest ->
        let ({ table; _ } as cache : t) = Lazy.force cache in
        set_with_stat cache ~table ~recent:recent_files path digest stats);
      result
    in
    fun path ->
      Digest_result.catch_fs_errors (fun () ->
        match Digest_result.stat path with
        | Ok stats -> refresh_sync stats path
        | Error error -> Error error)
  ;;

  let peek (cache : t) ~table ~recent path ~f ~emit =
    match Path.Table.find table path with
    | None -> None
    | Some (x : _ file) ->
      Some
        (if x.stats_checked = cache.checked_key
         then Ok x.contents
         else (
           (* The [stat] below follows symlinks. *)
           let path_string = Path.to_string path in
           match
             Dune_digest.Digest_result.catch_fs_errors (fun () ->
               match Stat.stat path_string with
               | exception Unix.Unix_error (ENOENT, _, _) -> Error No_such_file
               | stats -> Ok stats)
           with
           | Error e -> Error e
           | Ok stats ->
             if Stats.equal_stat x.stats stats
             then (
               (* Even though we're modifying the [stats_checked] field, we don't
                  need to mark the workspace cache dirty here. This is because
                  [checked_key] is incremented every time we load from disk, which
                  makes it so that [stats_checked < checked_key] for all entries
                  after loading, regardless of whether we save the new value here
                  or not. *)
               x.stats_checked <- cache.checked_key;
               Ok x.contents)
             else (
               let reduced_stats = Stats.of_stat stats in
               let contents = f path stats in
               Result.iter contents ~f:(fun contents ->
                 emit
                   path
                   ~old_contents:x.contents
                   ~new_contents:contents
                   ~old_stats:x.stats
                   ~new_stats:reduced_stats;
                 Workspace_cache.mark_dirty ();
                 set_max_timestamp cache ~recent path stats;
                 x.contents <- contents;
                 x.stats <- reduced_stats;
                 x.stats_checked <- cache.checked_key);
               contents)))
  ;;

  module Untracked = struct
    let source_or_external_file path =
      let path = Path.outside_build_dir path in
      let ({ table; _ } as cache : t) = Lazy.force cache in
      match
        peek
          cache
          ~table
          ~recent:recent_files
          path
          ~f:digest_path_with_stats
          ~emit:(fun path ~old_contents ~new_contents ~old_stats ~new_stats ->
            Dune_trace.emit ~buffered:true Digest (fun () ->
              Dune_trace.Event.Digest.redigest
                ~path
                ~old_digest:(Digest.to_string old_contents)
                ~new_digest:(Digest.to_string new_contents)
                ~old_stats:(Stats.to_dyn old_stats)
                ~new_stats:(Stats.to_dyn new_stats)))
      with
      | Some digest_result -> digest_result
      | None -> refresh path
    ;;

    let invalidate_cached_timestamp (cache : t) ~table path =
      let path = Path.outside_build_dir path in
      match Path.Table.find table path with
      | None -> ()
      | Some (entry : _ file) ->
        (* Make [stats_checked] unequal to [cache.checked_key] so that [peek]
         is forced to re-[stat] the [path]. *)
        entry.stats_checked <- cache.checked_key - 1
    ;;

    let invalidate_cached_timestamp_file path =
      let ({ table; _ } as cache : t) = Lazy.force cache in
      invalidate_cached_timestamp cache ~table path
    ;;

    let invalidate_cached_timestamp_dirs path =
      let ({ dir_contents = table; _ } as cache : t) = Lazy.force cache in
      invalidate_cached_timestamp cache ~table path
    ;;

    let readdir =
      let readdir path =
        match Path.Untracked.readdir_unsorted_with_kinds path with
        | Ok s -> Ok (Dir_contents.of_list s)
        | Error e -> Error (Digest_result.Error.Unix_error e)
      in
      let unix_error_of_digest_error path =
        let arg = Path.Outside_build_dir.to_string path in
        let create error ~syscall = Unix_error.Detailed.create error ~syscall ~arg in
        function
        | Digest_result.Error.Unix_error e -> e
        | No_such_file | Broken_symlink -> create ENOENT ~syscall:"stat"
        | Cyclic_symlink -> create ELOOP ~syscall:"stat"
        | Unexpected_kind _ -> create ENOTDIR ~syscall:"readdir"
        | Unrecognized _ -> create (EUNKNOWNERR 0) ~syscall:"stat"
      in
      fun path ->
        match
          let path = Path.outside_build_dir path in
          let ({ dir_contents = table; _ } as cache : t) = Lazy.force cache in
          match
            peek
              cache
              ~table
              ~recent:recent_dirs
              path
              ~f:(fun path _stat -> readdir path)
              ~emit:(fun path ~old_contents ~new_contents ~old_stats ~new_stats ->
                Dune_trace.emit ~buffered:true Digest (fun () ->
                  Dune_trace.Event.Digest.reread_dir
                    ~path
                    ~old_contents:(Dir_contents.to_dyn old_contents)
                    ~new_contents:(Dir_contents.to_dyn new_contents)
                    ~old_stats:(Stats.to_dyn old_stats)
                    ~new_stats:(Stats.to_dyn new_stats)))
          with
          | Some contents -> contents
          | None ->
            (match Stat.stat (Path.to_string path) with
             | exception Unix.Unix_error (e, x, y) ->
               Error (Digest_result.Error.Unix_error (e, x, y))
             | stat ->
               let contents = readdir path in
               Result.iter contents ~f:(fun contents ->
                 set_with_stat cache ~table ~recent:recent_dirs path contents stat);
               contents)
        with
        | Ok s -> Ok s
        | Error e -> Error (unix_error_of_digest_error path e)
    ;;
  end

  let load () = Workspace_cache.load_fs_memo ()

  let entries ({ table; _ } : t) =
    let entries = ref [] in
    Path.Table.iteri table ~f:(fun ~key ~data -> entries := (key, data) :: !entries);
    List.sort !entries ~compare:(fun (path_a, _) (path_b, _) ->
      Path.compare path_a path_b)
  ;;
end

module Source_file_copy_cache = struct
  let find_entry dst =
    let copies = Workspace_cache.source_file_copies () in
    match Path.Build.Table.find copies dst with
    | None -> None
    | Some ({ Workspace_cache.Source_file_copy.generation; _ } as entry) ->
      if Workspace_cache.is_generation_valid dst ~generation
      then Some entry
      else (
        Workspace_cache.mark_dirty ();
        Path.Build.Table.remove copies dst;
        None)
  ;;

  let dst_stats dst =
    find_entry dst
    |> Option.map ~f:(fun { Workspace_cache.Source_file_copy.dst_stats; _ } -> dst_stats)
  ;;

  let find ~src ~dst ~src_stats =
    match find_entry dst with
    | Some
        { Workspace_cache.Source_file_copy.src = cached_src
        ; src_stats = Some cached_src_stats
        ; dst_digest
        ; _
        }
      when Path.Source.equal src cached_src
           && Cached_digest.Stats.equal_stat cached_src_stats src_stats -> Some dst_digest
    | None | Some _ -> None
  ;;

  let store ~src ~dst ~src_stats ~dst_stats ~dst_digest =
    let src_stats = Cached_digest.Stats.of_stat src_stats in
    let dst_stats = Cached_digest.Stats.of_stat dst_stats in
    let cache = Lazy.force Cached_digest.cache in
    Cached_digest.record_source_file_copy_timestamp
      cache
      dst
      (Cached_digest.Stats.newest_timestamp src_stats);
    Workspace_cache.mark_dirty ();
    Path.Build.Table.set
      (Workspace_cache.source_file_copies ())
      dst
      { Workspace_cache.Source_file_copy.src
      ; src_stats = Some src_stats
      ; dst_stats
      ; dst_digest
      ; generation = Workspace_cache.subtree_generation ()
      }
  ;;

  let invalidate dst =
    match find_entry dst with
    | Some ({ src_stats = Some _; _ } as data) ->
      Workspace_cache.mark_dirty ();
      data.src_stats <- None
    | None | Some _ -> ()
  ;;

  let remove dst =
    let t = Workspace_cache.source_file_copies () in
    if Path.Build.Table.mem t dst
    then (
      Workspace_cache.mark_dirty ();
      Path.Build.Table.remove t dst)
  ;;
end

let source_file_copy_matches ~src_path ~dst_path ~src_perm ~src_size ~dst_perm ~dst_size =
  let executable perm =
    Permissions.test_any Permissions.execute (Permissions.Mode.of_int perm)
  in
  src_size = dst_size
  && executable src_perm = executable dst_perm
  &&
  match Io.compare_files src_path dst_path with
  | Eq -> true
  | Lt | Gt -> false
  | exception (_ : exn) -> false
;;

let source_file_copy_is_up_to_date ~src ~dst =
  let src_path = Path.source src in
  let dst_path = Path.build dst in
  let dst_stats =
    match Source_file_copy_cache.dst_stats dst with
    | Some _ as stats -> stats
    | None ->
      (match Stat.stat (Path.to_string dst_path) with
       | { kind = S_REG; _ } as stats -> Some (Cached_digest.Stats.of_stat stats)
       | _ -> None
       | exception (_ : exn) -> None)
  in
  match Stat.stat (Path.to_string src_path), dst_stats with
  | { kind = S_REG; perm = src_perm; size = src_size; _ }, Some dst_stats ->
    source_file_copy_matches
      ~src_path
      ~dst_path
      ~src_perm
      ~src_size
      ~dst_perm:(Workspace_cache.Fs_memo.Stats.perm dst_stats)
      ~dst_size:(Workspace_cache.Fs_memo.Stats.size dst_stats)
  | _ -> false
  | exception (_ : exn) -> false
;;

let invalidate_cached_timestamps = Cached_digest.invalidate_cached_timestamps

module Debug = struct
  type selector =
    | Exact of Path.t
    | Direct_children_of of Path.t

  let selectors paths =
    List.map paths ~f:(fun path ->
      match
        Unix_error.Detailed.catch (fun path -> Unix.stat (Path.to_string path)) path
      with
      | Ok { Unix.st_kind = S_DIR; _ } -> Direct_children_of path
      | Ok { Unix.st_kind = _; _ } | Error _ -> Exact path)
  ;;

  let matches selectors path =
    match selectors with
    | [] -> true
    | selectors ->
      List.exists selectors ~f:(function
        | Exact selected -> Path.equal path selected
        | Direct_children_of dir ->
          (match Path.parent path with
           | Some parent -> Path.equal parent dir
           | None -> false))
  ;;

  let selected_entries db paths =
    let selectors = selectors paths in
    Cached_digest.entries db |> List.filter ~f:(fun (path, _) -> matches selectors path)
  ;;

  let entry_repr =
    Repr.record
      "fs-memo-debug-entry"
      [ Repr.field "path" (Repr.abstract Path.to_dyn) ~get:(fun (path, _) -> path)
      ; Repr.mutable_field
          "contents"
          (Repr.abstract Digest.to_dyn)
          ~get:(fun (_, ({ contents; _ } : _ Cached_digest.file)) -> contents)
      ; Repr.mutable_field
          "stats"
          Cached_digest.Stats.repr
          ~get:(fun (_, ({ stats; _ } : _ Cached_digest.file)) -> stats)
      ; Repr.mutable_field
          "stats_checked"
          Repr.int
          ~get:(fun (_, ({ stats_checked; _ } : _ Cached_digest.file)) -> stats_checked)
      ]
  ;;

  let entry_to_dyn = Repr.to_dyn entry_repr

  let load_exn () =
    match Cached_digest.load () with
    | Some db -> db
    | None ->
      User_error.raise
        [ Pp.textf
            "No digest database found at %s"
            (Path.to_string_maybe_quoted Workspace_cache.file)
        ]
  ;;

  let dump_digest_db paths =
    let (({ checked_key; max_timestamp; _ } : Cached_digest.t) as db) = load_exn () in
    let entries =
      selected_entries db paths
      |> List.map ~f:(fun (path, file) -> entry_to_dyn (path, file))
    in
    Dyn.Record
      [ "checked_key", Int checked_key
      ; "max_timestamp", Int (Time.to_ns max_timestamp)
      ; "entries", List entries
      ]
  ;;

  type finding =
    { status : string
    ; path : Path.t
    ; cached_digest : Digest.t
    ; actual : Digest_result.t
    }

  let current_digest path =
    match
      Digest_result.catch_fs_errors (fun () ->
        match Digest_result.stat path with
        | Ok stats ->
          Ok
            ( Some (Cached_digest.Stats.of_stat stats)
            , Cached_digest.digest_path_with_stats path stats )
        | Error error -> Error error)
    with
    | Ok current -> current
    | Error error -> None, Error error
  ;;

  let finding_repr =
    Repr.record
      "fs-memo-debug-finding"
      [ Repr.field "status" Repr.string ~get:(fun t -> t.status)
      ; Repr.field "path" (Repr.abstract Path.to_dyn) ~get:(fun t -> t.path)
      ; Repr.field "cached_digest" (Repr.abstract Digest.to_dyn) ~get:(fun t ->
          t.cached_digest)
      ; Repr.field "actual" (Repr.abstract Digest_result.to_dyn) ~get:(fun t -> t.actual)
      ]
  ;;

  let finding_to_dyn = Repr.to_dyn finding_repr

  let check_digest_db paths =
    let db = load_exn () in
    selected_entries db paths
    |> List.filter_map
         ~f:
           (fun
             ( path
             , ({ contents = cached_digest; stats; stats_checked = _ } :
                 _ Cached_digest.file) )
           ->
           let current_stats, actual = current_digest path in
           if Digest_result.equal actual (Ok cached_digest)
           then None
           else (
             let status =
               match current_stats with
               | Some current_stats when Cached_digest.Stats.equal stats current_stats ->
                 "invalid"
               | Some _ | None -> "stale"
             in
             Some (finding_to_dyn { status; path; cached_digest; actual })))
    |> Dyn.list Fun.id
  ;;
end

(* This module caches only a subset of fields of [Unix.stats] because other
   fields are currently unused.

   Note that we specifically do not want to cache [mtime] and [ctime] because
   these fields can change too often: for example, when a temporary file is
   created in a watched directory. *)
module Reduced_stats = struct
  type t =
    { st_dev : int
    ; st_ino : int
    ; st_kind : Unix.file_kind
    }

  let of_unix_stats { Unix.st_dev; st_ino; st_kind; _ } = { st_dev; st_ino; st_kind }

  let equal x y =
    Int.equal x.st_dev y.st_dev
    && Int.equal x.st_ino y.st_ino
    && File_kind.equal x.st_kind y.st_kind
  ;;
end

module Fs_cache = struct
  (* CR-someday amokhov: Persistently store the caches of (some?) operations. *)

  (* CR-someday amokhov: Implement garbage collection. *)

  (** A cached file-system operation on a [Path.Outside_build_dir.t] whose result
    type is ['a]. For example, an operation to check if a path exists returns
    ['a = bool].

    Currently we do not expose a way to construct such cached operations; see
    the [Untracked] module for a few predefined ones. *)

  type 'a t =
    { name : string (* For debugging *)
    ; sample : Path.Outside_build_dir.t -> 'a
    ; cache : 'a Path.Outside_build_dir.Table.t
    ; equal : 'a -> 'a -> bool (* Used to implement cutoff *)
    }

  let create name ~sample ~equal : 'a t =
    { name; sample; equal; cache = Path.Outside_build_dir.Table.create 128 }
  ;;

  (* If the cache contains the result of applying an operation to a path, return
     it. Otherwise, perform the operation, store the result in the cache, and
     then return it. *)
  let read { sample; cache; _ } path =
    match Path.Outside_build_dir.Table.find cache path with
    | Some cached_result -> cached_result
    | None ->
      let result = sample path in
      Path.Outside_build_dir.Table.add_exn cache path result;
      result
  ;;

  let evict { cache; _ } path = Path.Outside_build_dir.Table.remove cache path
  let clear { cache; _ } = Path.Outside_build_dir.Table.clear cache

  let update { sample; cache; equal; name } path =
    let result =
      match Path.Outside_build_dir.Table.find cache path with
      | None -> `Skipped
      | Some old_result ->
        let new_result = sample path in
        if equal old_result new_result
        then `Unchanged
        else (
          Path.Outside_build_dir.Table.set cache path new_result;
          `Changed)
    in
    Dune_trace.emit ~buffered:true Cache (fun () ->
      Dune_trace.Event.Cache.fs_update ~cache_type:name ~path result);
    result
  ;;

  module Untracked = struct
    (* A few predefined cached operations. They are "untracked" in the sense that
       the user is responsible for tracking the file system and manually calling
       the [update] function to bring the stored results up to date.

       See later in this module for tracked versions of these operations. *)
    let path_stat =
      let sample path =
        Path.outside_build_dir path
        |> Path.Untracked.stat
        |> Result.map ~f:Reduced_stats.of_unix_stats
      in
      create
        "path_stat"
        ~sample
        ~equal:(Result.equal Reduced_stats.equal Unix_error.Detailed.equal)
    ;;

    (* CR-someday amokhov: There is an overlap in functionality between this
       module and [cached_digest.ml]. In particular, digests are stored twice,
      in two separate tables. We should find a way to merge the tables into one.
    *)
    let file_digest =
      let sample p = Cached_digest.Untracked.source_or_external_file p in
      create "file_digest" ~sample ~equal:Digest_result.equal
    ;;

    let dir_contents =
      let sample p = Cached_digest.Untracked.readdir p in
      create
        "dir_contents"
        ~sample
        ~equal:(Result.equal Dir_contents.equal Unix_error.Detailed.equal)
    ;;
  end
end

(* Watching and invalidating paths. *)
module Watcher : sig
  val init : dune_file_watcher:Dune_scheduler.File_watcher.t option -> Memo.Invalidation.t
  val enabled : unit -> bool

  (* Watch a path. You should call this function *before* accessing the file
     system to prevent possible races.

     If [try_to_watch_via_parent = true], the watcher will attempt to watch the
     path by watching its parent directory, falling back to watching the path
     directly if there is no parent. This is an optimisation that allows us to
     reduce the number of watched paths: typically, the number of directories is
     a lot smaller than the number of files. *)
  val watch : try_to_watch_via_parent:bool -> Path.Outside_build_dir.t -> unit Memo.t

  (* Track a source file copied to [dst] without digesting the source file. *)
  val track_source_file_copy : src:Path.Source.t -> dst:Path.Build.t -> unit Memo.t

  (* Invalidate a path after receiving an event from the file watcher. *)
  val invalidate : Path.Outside_build_dir.t -> Memo.Invalidation.t
end = struct
  (* A record of a call to [watch] made while the file watcher was missing. *)
  type watch_record =
    { accessed_path : Path.Outside_build_dir.t
    ; path_to_watch : Path.Outside_build_dir.t
    }

  (* CR-someday amokhov: We should try to simplify the initialisation of the
     file watcher. We probably no longer need this complexity because we no
     longer use an external process for file-watching. *)

  (* This module can be in three possible states:

     - It starts in [Waiting_for_file_watcher], accumulating [watched_record]s
       to pass them to the file watcher once it has been initialised.

     - If the file watcher turns out to be missing, the state [No_file_watcher]
       is used to indicate that there is no need to accumulate [watched_record]s.

     - [File_watcher] holds [Dune_scheduler.File_watcher.t] once it has been initialised
       and all previously collected [watched_record]s have been passed to it. *)
  type state =
    | Waiting_for_file_watcher of watch_record list
    | No_file_watcher
    | File_watcher of Dune_scheduler.File_watcher.t

  (* Ideally this should be an [Fdecl] instead of a mutable reference, but there
     are currently two reasons why it's not:

     - We read the workspace file before the file watcher has been initialised,
       so [init] is called after [state] is used. We accumulate [watch_record]s to
       process them when [init] is finally called.

     - There are tests that call [Scheduler.go] multiple times, therefore [init]
       can be called multiple times. Since these tests don't use the file watcher,
       it shouldn't be a problem. *)
  let state = ref (Waiting_for_file_watcher [])

  let enabled () =
    match !state with
    | No_file_watcher -> false
    | Waiting_for_file_watcher _ | File_watcher _ -> true
  ;;

  (* CR-someday aalekseyev: For [watch_path] to work correctly we need to ensure
     that the parent directory of [path] exists. That's certainly not guaranteed
     by the [Fs_memo] API, so we should do something to make it more robust, but
     I believe that is masked by the fact that we usually (always?) look at the
     source directory before looking for files in that directory.

     It might seem that the [`Does_not_exist] "fall back to the containing dir"
     trick used below can be extended to fall back all the way to the root, but
     it can't be because watching the root is not sufficient to receive events
     for creation of "root/a/b/c" -- for that we need to watch "root/a/b". *)
  let watch_path watcher path =
    match Dune_scheduler.File_watcher.add_watch watcher path with
    | Ok () -> ()
    | Error `Does_not_exist ->
      (* If we're at the root of the workspace (or the Unix root) then we can't
         get [`Does_not_exist] because Dune can't start without a workspace and
         the Unix root always exists. Hence, the [_exn] below can't raise,
         except if the user deletes the workspace directory under our feet, in
         which case all bets are off. *)
      let containing_dir = Path.parent_exn path in
      (* If the [path] is absent, we need to wait for it to be created by
         watching the parent. We still try to add a watch for the [path] itself
         after that succeeds, in case the [path] was created already before we
         started watching its parent. *)
      (match Dune_scheduler.File_watcher.add_watch watcher containing_dir with
       | Ok () -> ()
       | Error `Does_not_exist ->
         Log.info
           "Attempted to add watch to non-existent directory"
           [ "path", Dyn.string (Path.to_string containing_dir) ]);
      (match Dune_scheduler.File_watcher.add_watch watcher path with
       | Error `Does_not_exist | Ok () -> ())
  ;;

  let watch_or_record_path ~accessed_path ~path_to_watch =
    match !state with
    | Waiting_for_file_watcher watch_records ->
      state := Waiting_for_file_watcher ({ accessed_path; path_to_watch } :: watch_records)
    | No_file_watcher -> ()
    | File_watcher dune_file_watcher ->
      let path_to_watch = Path.outside_build_dir path_to_watch in
      watch_path dune_file_watcher path_to_watch
  ;;

  (* This comment applies to both memoization tables below.

     It may seem weird that we are adding a watch on every invalidation of the
     cell. This is OK because [Dune_scheduler.File_watcher.add_watch] is idempotent, in
     the sense that we are not accumulating watches. In fact, if a path
     disappears then we lose the watch and have to re-establish it, so doing it
     on every computation is sometimes necessary. *)
  let memo_for_watching_directly =
    Memo.create
      "fs_memo_for_watching_directly"
      ~input:(module Path.Outside_build_dir)
      ~initial_store_size:2048
      (fun accessed_path ->
         watch_or_record_path ~accessed_path ~path_to_watch:accessed_path;
         Memo.return ())
  ;;

  let watch_via_parent accessed_path =
    let path_to_watch =
      Option.value (Path.Outside_build_dir.parent accessed_path) ~default:accessed_path
    in
    watch_or_record_path ~accessed_path ~path_to_watch
  ;;

  let memo_for_watching_via_parent =
    Memo.create
      "fs_memo_for_watching_via_parent"
      ~input:(module Path.Outside_build_dir)
      ~initial_store_size:4096
      (fun accessed_path ->
         watch_via_parent accessed_path;
         Memo.return ())
  ;;

  let source_file_copy_targets = Path.Source.Table.create 128

  let memo_for_source_file_copies =
    Memo.create
      "fs_memo_for_source_file_copies"
      ~input:(module Path.Source)
      (fun src ->
         watch_via_parent (In_source_dir src);
         Memo.return ())
  ;;

  let watch ~try_to_watch_via_parent path =
    match !state with
    | No_file_watcher -> Memo.return ()
    | Waiting_for_file_watcher _ | File_watcher _ ->
      (match try_to_watch_via_parent with
       | false -> Memo.exec memo_for_watching_directly path
       | true -> Memo.exec memo_for_watching_via_parent path)
  ;;

  let track_source_file_copy ~src ~dst =
    match !state with
    | No_file_watcher -> Memo.return ()
    | Waiting_for_file_watcher _ | File_watcher _ ->
      let targets =
        match Path.Source.Table.find source_file_copy_targets src with
        | None -> Path.Build.Set.singleton dst
        | Some targets -> Path.Build.Set.add targets dst
      in
      Path.Source.Table.set source_file_copy_targets src targets;
      Memo.exec memo_for_source_file_copies src
  ;;

  let update_all p =
    Cached_digest.Untracked.invalidate_cached_timestamp_file p;
    Cached_digest.Untracked.invalidate_cached_timestamp_dirs p;
    let dir_contents = Fs_cache.(update Untracked.dir_contents) p in
    let digest = Fs_cache.(update Untracked.file_digest) p in
    let stat = Fs_cache.(update Untracked.path_stat) p in
    List.fold_left [ stat; digest; dir_contents ] ~init:`Skipped ~f:(fun x y ->
      match x, y with
      | `Skipped, res | res, `Skipped -> res
      | `Changed, _ | _, `Changed -> `Changed
      | `Unchanged, `Unchanged -> `Unchanged)
  ;;

  (* CR-someday amokhov: We share Memo tables for tracking different file-system
     operations. This saves some memory, but leads to recomputing more memoized
     functions than necessary. We can use a separate table for each [Fs_cache]
     operation, or even better use [Fs_cache] tables in Memo directory, e.g. via
     [Memo.create_with_store]. *)
  let invalidate path =
    let reason : Memo.Invalidation.Reason.t =
      Path_changed (Path.outside_build_dir path)
    in
    let source_file_copies =
      match path with
      | Path.Outside_build_dir.External _ -> Memo.Invalidation.empty
      | In_source_dir src ->
        (match Path.Source.Table.find source_file_copy_targets src with
         | None -> Memo.Invalidation.empty
         | Some targets ->
           (* Avoid returning an invalidation for content-preserving events (e.g.
              promotions rewriting identical contents or [touch]): any non-empty
              invalidation cancels an in-progress watch build and restarts it. *)
           if
             Path.Build.Set.for_all targets ~f:(fun dst ->
               source_file_copy_is_up_to_date ~src ~dst)
           then Memo.Invalidation.empty
           else (
             Path.Build.Set.iter targets ~f:Source_file_copy_cache.invalidate;
             Memo.Node.invalidate (Memo.node memo_for_source_file_copies src) ~reason))
    in
    match update_all path with
    | `Skipped | `Unchanged -> source_file_copies
    | `Changed ->
      Memo.Invalidation.combine
        source_file_copies
        (Memo.Invalidation.combine
           (Memo.Node.invalidate (Memo.node memo_for_watching_directly path) ~reason)
           (Memo.Node.invalidate (Memo.node memo_for_watching_via_parent path) ~reason))
  ;;

  let init ~dune_file_watcher =
    match !state with
    | File_watcher _ ->
      Code_error.raise
        "Called [Fs_memo.init] a second time after a file watcher was already set up"
        []
    | No_file_watcher ->
      (* It would be nice to disallow this branch to simplify things, but there
         are tests that call [Scheduler.go] multiple times, therefore [init]
         gets called multiple times with [dune_file_watcher = None]. Since they
         don't use the file watcher, it shouldn't be a problem. *)
      if Option.is_some dune_file_watcher
      then
        Code_error.raise
          "Called [Fs_memo.init] a second time after a file watcher was already declared \
           as missing"
          [];
      Memo.Invalidation.empty
    | Waiting_for_file_watcher watch_records ->
      (match dune_file_watcher with
       | None ->
         state := No_file_watcher;
         Memo.Invalidation.empty
       | Some watcher ->
         state := File_watcher watcher;
         Memo.Invalidation.map_reduce
           watch_records
           ~f:(fun { accessed_path; path_to_watch } ->
             let path_to_watch = Path.outside_build_dir path_to_watch in
             watch_path watcher path_to_watch;
             invalidate accessed_path))
  ;;
end

(* CR-someday amokhov: The current implementation doesn't handle symbolic links
   correctly. Instead of running [path_stat] on [path] directly and watching the
   [path] via its parent, we should watch all intermediate symbolic links, if
   there are any. If any of them changes, the whole chain should be invalidated
   and re-traversed/re-watched again. *)
let path_stat path =
  let* () = Watcher.watch ~try_to_watch_via_parent:true path in
  match Fs_cache.read Fs_cache.Untracked.path_stat path with
  | Ok { st_dev = _; st_ino = _; st_kind = S_DIR } as result ->
    (* If [path] is a directory, we conservatively watch it directly too,
       because its stats may change in a way that doesn't trigger an event in
       the parent. We probably don't care about such changes for now because
       they correspond to the fields that are not included into [Reduced_stats].
       Still, to safeguard against future changes to [Reduced_stats], we watch
       the [path] directly. This doesn't cost us much since we would likely end
       up watching this directory anyway. *)
    let+ () = Watcher.watch ~try_to_watch_via_parent:false path in
    result
  | result -> Memo.return result
;;

(* We currently implement [file_exists] and [dir_exists] functions by calling
   [Fs_cache.path_stat] instead of creating separate [Fs_cache] primitives. Here
   are some reasons for doing this:

   - Semantically, this is equivalent because [Fpath.exists] is also implemented
     by checking that the [stat] call succeeds (see [caml_sys_file_exists]).

   - [Fs_cache.path_stat] doesn't change too often because the resulting record
     [Reduced_stats] doesn't include frequently changing fields like [mtime].
     Technically, it can still change while [file_exists] remains [false], for
     example, if the [st_kind] field changes from [S_DIR] to [S_LNK]. In this case
     Dune will restart unnecessarily, but such changes are rare, so we don't care.

   - Reusing [Fs_cache.path_stat] helps us to reduce the number of [stat] calls,
     i.e. we can do just one call to answer both [path_stat] and [file_exists].

   - Having a smaller number of primitives in [Fs_cache] is better because it
     makes it easier to think about reasons for restarting the current build and
     avoids unnecessary cache tables in [Fs_cache]. *)
let path_kind path =
  path_stat path
  >>| function
  (* If the set of ignored fields below changes, it may be necessary to
     introduce a separate [Fs_cache.path_kind] primitive to avoid unnecessary
     restarts. *)
  | Ok { st_dev = _; st_ino = _; st_kind } -> Ok st_kind
  | Error _ as error -> error
;;

let file_exists path =
  path_kind path
  >>| function
  | Ok kind -> File_kind.equal kind S_REG
  | Error (_ : Unix_error.Detailed.t) -> false
;;

let is_directory path =
  path_kind path
  >>| function
  | Ok kind -> Ok (File_kind.equal kind S_DIR)
  | Error e -> Error e
;;

let dir_exists path =
  path_kind path
  >>| function
  | Ok kind -> File_kind.equal kind S_DIR
  | Error (_ : Unix_error.Detailed.t) -> false
;;

(* CR-someday amokhov: It is unclear if we got the layers of abstraction right
   here. One could argue that caching is a higher-level concept compared to file
   watching, and we should expose this function from the [Cached_digest] module
   instead. For now, we keep it here because it seems nice to group all tracked
   file system access functions in one place, and exposing an uncached version
   of [file_digest] seems error-prone. We may need to rethink this decision. *)
let file_digest ?(force_update = false) path =
  if force_update
  then (
    Cached_digest.Untracked.invalidate_cached_timestamp_file path;
    Fs_cache.evict Fs_cache.Untracked.file_digest path);
  let+ () = Watcher.watch ~try_to_watch_via_parent:true path in
  Fs_cache.read Fs_cache.Untracked.file_digest path
;;

let file_digest_exn ~loc path =
  let report_user_error details =
    let+ loc = loc () in
    User_error.raise
      ?loc
      (Pp.textf "File unavailable: %s" (Path.External.to_string_maybe_quoted path)
       :: details)
  in
  file_digest (External path)
  >>= function
  | Ok digest -> Memo.return digest
  | Error e ->
    if Digest_result.Error.no_such_file e
    then report_user_error []
    else report_user_error [ Digest_result.Error.pp e (Path.external_ path) ]
;;

let dir_contents ?(force_update = false) path =
  if force_update
  then (
    Cached_digest.Untracked.invalidate_cached_timestamp_dirs path;
    Fs_cache.evict Fs_cache.Untracked.dir_contents path);
  let+ () = Watcher.watch ~try_to_watch_via_parent:false path in
  Fs_cache.read Fs_cache.Untracked.dir_contents path
;;

(* CR-someday amokhov: For now, we do not cache the result of this operation
   because the result's type depends on [f]. There are only two call sites of
   [with_lexbuf_from_file], so perhaps we could just replace this more general
   function with two simpler ones that can be cached independently. *)
let tracking_file_digest path =
  if not (Watcher.enabled ())
  then Memo.return ()
  else
    let+ () = Watcher.watch ~try_to_watch_via_parent:true path in
    (* This is a bit of a hack. By reading [file_digest], we cause the [path] to
       be recorded in the [Fs_cache.Untracked.file_digest], so the build will be
       restarted if the digest changes. *)
    let (_ : Digest_result.t) = Fs_cache.read Fs_cache.Untracked.file_digest path in
    ()
;;

let with_lexbuf_from_file path ~f =
  let+ () = tracking_file_digest path in
  Io.Untracked.with_lexbuf_from_file_exn (Path.outside_build_dir path) ~f
;;

let file_contents path =
  let+ () = tracking_file_digest path in
  Io.read_file_exn (Path.outside_build_dir path)
;;

(* When a file or directory is created or deleted, we need to also invalidate
   the parent directory, so that the [dir_contents] queries are re-executed. *)
let invalidate_path_and_its_parent path =
  Memo.Invalidation.combine
    (Watcher.invalidate path)
    (match Path.Outside_build_dir.parent path with
     | None -> Memo.Invalidation.empty
     | Some path -> Watcher.invalidate path)
;;

let invalidate_cache path =
  let (_ : Memo.Invalidation.t) = invalidate_path_and_its_parent path in
  ()
;;

(* CR-someday amokhov: The way we currently treat file system events is simple
   and robust but doesn't take advantage of all the information we receive. Here
   are some ideas for future optimisation:

   - Don't invalidate [file_exists] queries on [File_changed] events.

   - If [file_exists] currently returns [true] and we receive a corresponding
     [Deleted] event, we can change the result to [false] without rerunning the
     [Fpath.exists] function. Similarly for the case where [file_exists] is
     [false] and we receive a corresponding [Created] event.

   - Finally, the result of [dir_contents] queries can be updated without
     calling [Path.Untracked.readdir_unsorted_with_kinds]: we know which file or
     directory should be added to or removed from the result. *)
let handle_fs_event ({ kind; path } : Dune_scheduler.Event.Fs_memo_event.t)
  : Memo.Invalidation.t
  =
  match Path.destruct_build_dir path with
  | `Inside path ->
    (* This can occur on MacOS, where fsevents reports absolute paths that we
       localize. Some paths in the build directory are read as external inputs,
       such as tool lock directories, so invalidate them as such. *)
    Platform.assert_os Darwin;
    invalidate_path_and_its_parent
      (External (Path.External.of_string (Path.to_absolute_filename (Path.build path))))
  | `Outside path ->
    (match kind with
     | File_changed -> Watcher.invalidate path
     | Created | Deleted | Unknown -> invalidate_path_and_its_parent path)
;;

(* Events were lost, so anything we know about the file system may be stale:
   forget it all, not only the results computed from it. *)
let handle_queue_overflow () =
  Fs_cache.clear Fs_cache.Untracked.path_stat;
  Fs_cache.clear Fs_cache.Untracked.file_digest;
  Fs_cache.clear Fs_cache.Untracked.dir_contents;
  Cached_digest.invalidate_cached_timestamps ();
  Memo.Invalidation.invalidate_caches ~reason:Event_queue_overflow
;;

let track_source_file_copy = Watcher.track_source_file_copy
let init = Watcher.init

module Untracked = struct
  let file_digest = Fs_cache.read Fs_cache.Untracked.file_digest
  let path_stat = Fs_cache.read Fs_cache.Untracked.path_stat
end
