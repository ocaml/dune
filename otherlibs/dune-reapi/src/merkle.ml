open Stdune
module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2

type blob_source =
  | In_memory of string
  | On_disk of string

type blob =
  { digest : Digest.t
  ; source : blob_source
  }

type tree =
  { root_digest : Digest.t
  ; blobs_tbl : blob Digest.Tbl.t
  }

let blobs { blobs_tbl; _ } = Digest.Tbl.fold (fun _ v acc -> v :: acc) blobs_tbl []
let encode_proto to_proto msg = to_proto msg |> Ocaml_protoc_plugin.Writer.contents

let is_executable_mode perm =
  Permissions.test_any Permissions.execute (Permissions.Mode.of_int perm)
;;

let file_perm ~executable =
  Permissions.Mode.(if executable then executable_file else default_file)
  |> Permissions.Mode.to_int
;;

let validate_entry_name name =
  match Filename.of_string name with
  | Some _ when not (String.contains name '\000') -> Ok name
  | _ -> Result.errorf "unsafe REAPI entry name %S" name
;;

let is_valid_entry_name_slice s ~pos ~len =
  len > 0
  && (not (len = 1 && Char.equal (String.unsafe_get s pos) '.'))
  && (not
        (len = 2
         && Char.equal (String.unsafe_get s pos) '.'
         && Char.equal (String.unsafe_get s (pos + 1)) '.'))
  && String.index_from_unchecked s pos '/' = -1
  && String.index_from_unchecked s pos '\000' = -1
;;

let parse_rel_path ~allow_empty path =
  if String.contains path '\000'
  then Result.errorf "unsafe REAPI path containing NUL: %S" path
  else if String.is_empty path
  then if allow_empty then Ok Path.Local.root else Error "unsafe empty REAPI output path"
  else if Path.Local.is_canonicalized path
  then Ok (Path.Local.of_string path)
  else if Char.equal path.[0] '/'
  then Result.errorf "unsafe absolute REAPI output path %S" path
  else Result.errorf "unsafe REAPI output path %S" path
;;

let mkdir_p dir =
  if String.is_empty dir
  then ()
  else (
    match Fpath.mkdir_p_strict dir with
    | `Already_exists | `Created -> ()
    | `Not_a_dir ->
      Fpath.rm_rf dir;
      ignore (Fpath.mkdir_p dir : Fpath.mkdir_p_result))
;;

let ensure_safe_path ?verified_dirs ~root (local : Path.Local.t) =
  let is_verified p =
    match verified_dirs with
    | Some tbl -> String.Table.mem tbl p
    | None -> false
  in
  let mark_verified p =
    match verified_dirs with
    | Some tbl -> String.Table.set tbl p ()
    | None -> ()
  in
  if not (is_verified root)
  then (
    mkdir_p root;
    mark_verified root);
  let rec loop cur = function
    | [] -> Ok cur
    | seg :: rest ->
      let next = Filename.append cur seg in
      if is_verified next
      then loop next rest
      else (
        match Unix.lstat next with
        | { Unix.st_kind = Unix.S_DIR; _ } ->
          mark_verified next;
          loop next rest
        | { Unix.st_kind = Unix.S_LNK; _ } ->
          Result.errorf "refusing to traverse symlink %S while writing output" next
        | _ ->
          Fpath.rm_rf next;
          Unix.mkdir next 0o755;
          mark_verified next;
          loop next rest
        | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
          Unix.mkdir next 0o755;
          mark_verified next;
          loop next rest)
  in
  loop root (Path.Local.explode local)
;;

module Digest_cache = struct
  type key = int * int * float * int

  type path_entry =
    | Cached_file of
        { source : string
        ; digest : Digest.t
        ; is_executable : bool
        }
    | Cached_symlink of string

  type t =
    { mutex : Mutex.t
    ; mutable curr : (key, Digest.t) Stdlib.Hashtbl.t
    ; mutable prev : (key, Digest.t) Stdlib.Hashtbl.t
    ; mutable by_path : path_entry String.Table.t
    ; mutable rel_root : string
    ; mutable rel_root_slash : string
    ; mutable by_rel : path_entry String.Table.t
    }

  let max_entries = 65536

  let create () =
    { mutex = Mutex.create ()
    ; curr = Stdlib.Hashtbl.create 1024
    ; prev = Stdlib.Hashtbl.create 0
    ; by_path = String.Table.create 1024
    ; rel_root = ""
    ; rel_root_slash = ""
    ; by_rel = String.Table.create 1024
    }
  ;;

  let length t =
    Mutex.protect t.mutex (fun () ->
      Stdlib.Hashtbl.length t.curr + Stdlib.Hashtbl.length t.prev)
  ;;

  let clear_paths t =
    Mutex.protect t.mutex (fun () ->
      t.by_path <- String.Table.create 1024;
      t.by_rel <- String.Table.create 1024)
  ;;

  let key_of_stat (st : Unix.stats) = st.st_dev, st.st_ino, st.st_mtime, st.st_size

  let insert_unlocked t key d =
    if Stdlib.Hashtbl.length t.curr >= max_entries
    then (
      t.prev <- t.curr;
      t.curr <- Stdlib.Hashtbl.create 1024);
    Stdlib.Hashtbl.replace t.curr key d
  ;;

  let ensure_rel_root_unlocked t output_root =
    if not (String.equal t.rel_root output_root)
    then (
      t.rel_root <- output_root;
      t.rel_root_slash
      <- (if String.is_empty output_root || String.ends_with ~suffix:"/" output_root
          then output_root
          else output_root ^ "/");
      t.by_rel <- String.Table.create 1024)
  ;;

  let record_path_unlocked t ~path entry =
    String.Table.set t.by_path path entry;
    if not (String.is_empty t.rel_root_slash)
    then (
      match String.drop_prefix path ~prefix:t.rel_root_slash with
      | Some rel -> String.Table.set t.by_rel rel entry
      | None -> ())
  ;;

  let record t (st : Unix.stats) digest =
    let key = key_of_stat st in
    Mutex.protect t.mutex (fun () -> insert_unlocked t key digest)
  ;;

  let record_file t ~path (st : Unix.stats) digest =
    let key = key_of_stat st in
    let is_executable = is_executable_mode st.st_perm in
    let entry = Cached_file { source = path; digest; is_executable } in
    Mutex.protect t.mutex (fun () ->
      insert_unlocked t key digest;
      record_path_unlocked t ~path entry)
  ;;

  let record_symlink t ~path target =
    let entry = Cached_symlink target in
    Mutex.protect t.mutex (fun () -> record_path_unlocked t ~path entry)
  ;;

  let lookup_rel_unlocked t ~output_root rel =
    match String.Table.find t.by_rel rel with
    | Some _ as hit -> hit
    | None ->
      let source = Filename.concat output_root rel in
      (match String.Table.find t.by_path source with
       | Some entry as hit ->
         String.Table.set t.by_rel rel entry;
         hit
       | None -> None)
  ;;

  let find_all_paths t ~output_root ~input_files ~input_copies =
    Mutex.protect t.mutex (fun () ->
      ensure_rel_root_unlocked t output_root;
      let rec lookup_files acc = function
        | [] -> Some acc
        | rel :: rest ->
          (match lookup_rel_unlocked t ~output_root rel with
           | None -> None
           | Some entry -> lookup_files ((rel, entry) :: acc) rest)
      in
      let rec lookup_copies acc = function
        | [] -> Some acc
        | (rel, source) :: rest ->
          (match String.Table.find t.by_path source with
           | None -> None
           | Some entry -> lookup_copies ((rel, entry) :: acc) rest)
      in
      match lookup_files [] input_files with
      | None -> None
      | Some files ->
        (match lookup_copies [] input_copies with
         | None -> None
         | Some copies -> Some (files, List.rev copies)))
  ;;

  let find_paths_batch t ~output_root ~input_files ~input_copies =
    Mutex.protect t.mutex (fun () ->
      ensure_rel_root_unlocked t output_root;
      let files =
        List.map input_files ~f:(fun rel -> rel, lookup_rel_unlocked t ~output_root rel)
      in
      let copies =
        List.map input_copies ~f:(fun (rel, source) ->
          rel, source, String.Table.find t.by_path source)
      in
      files, copies)
  ;;

  let find_unlocked t key =
    match Stdlib.Hashtbl.find_opt t.curr key with
    | Some _ as hit -> hit
    | None ->
      (match Stdlib.Hashtbl.find_opt t.prev key with
       | Some d as hit ->
         insert_unlocked t key d;
         hit
       | None -> None)
  ;;

  let digest_file t path (st : Unix.stats) =
    let key = key_of_stat st in
    let is_executable = is_executable_mode st.st_perm in
    match
      Mutex.protect t.mutex (fun () ->
        match find_unlocked t key with
        | None -> None
        | Some d ->
          record_path_unlocked
            t
            ~path
            (Cached_file { source = path; digest = d; is_executable });
          Some d)
    with
    | Some d -> d
    | None ->
      let d = Digest.of_file path in
      Mutex.protect t.mutex (fun () ->
        insert_unlocked t key d;
        record_path_unlocked
          t
          ~path
          (Cached_file { source = path; digest = d; is_executable }));
      d
  ;;
end

let open_file_excl_or_replace ~path ~perm =
  try
    Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ] perm
  with
  | Unix.Unix_error (Unix.EEXIST, _, _) ->
    Fpath.rm_rf path;
    Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ] perm
;;

let write_file_raw ?digest_cache ?digest ~path ~perm contents =
  let raw_fd = open_file_excl_or_replace ~path ~perm in
  let fd = Fd.unsafe_of_unix_file_descr raw_fd in
  Exn.protect
    ~finally:(fun () -> Fd.close fd)
    ~f:(fun () ->
      (match Io.write_fd fd contents with
       | Ok () -> ()
       | Error exn -> raise exn);
      match digest_cache, digest with
      | Some cache, Some d -> Digest_cache.record_file cache ~path (Unix.fstat raw_fd) d
      | _ -> ())
;;

let write_file_under
      ?verified_dirs
      ?digest_cache
      ?digest
      ~root
      ~rel_path
      ~executable
      contents
  =
  let open Result.O in
  let* local = parse_rel_path ~allow_empty:false rel_path in
  let parent = Path.Local.parent_exn local in
  let file_name = Path.Local.basename local in
  let* parent_dir = ensure_safe_path ?verified_dirs ~root parent in
  let perm = file_perm ~executable in
  write_file_raw
    ?digest_cache
    ?digest
    ~path:(Filename.append parent_dir file_name)
    ~perm
    contents;
  Ok ()
;;

let write_symlink_under ~digest_cache ~root ~rel_path ~target =
  let open Result.O in
  let* local = parse_rel_path ~allow_empty:false rel_path in
  let parent = Path.Local.parent_exn local in
  let link_name = Path.Local.basename local in
  let* parent_dir = ensure_safe_path ~root parent in
  let dest = Filename.append parent_dir link_name in
  Fpath.rm_rf dest;
  Unix.symlink target dest;
  Digest_cache.record_symlink digest_cache ~path:dest target;
  Ok ()
;;

let ensure_dir_under ~root ~rel_path =
  let open Result.O in
  let* local = parse_rel_path ~allow_empty:true rel_path in
  ensure_safe_path ~root local
;;

type trie_entry =
  | Entry_file of
      { digest : Digest.t
      ; is_executable : bool
      }
  | Entry_symlink of string
  | Entry_dir of trie_dir

and trie_dir = trie_entry String.Table.t

type trie_builder =
  { root : trie_dir
  ; dirs : trie_dir Path.Local.Table.t
  ; mutable last_prefix : string
  ; mutable last_dir : trie_dir
  }

let create_trie_builder () =
  let root = String.Table.create 16 in
  { root; dirs = Path.Local.Table.create 32; last_prefix = ""; last_dir = root }
;;

let ensure_child_dir (dir : trie_dir) name : trie_dir =
  match String.Table.find dir name with
  | Some (Entry_dir sub) -> sub
  | Some (Entry_file _ | Entry_symlink _) | None ->
    let sub = String.Table.create 8 in
    String.Table.set dir name (Entry_dir sub);
    sub
;;

let rec ensure_dir_local (b : trie_builder) (dir : Path.Local.t) =
  if Path.Local.is_root dir
  then b.root
  else (
    match Path.Local.Table.find b.dirs dir with
    | Some node -> node
    | None ->
      let parent = ensure_dir_local b (Path.Local.parent_exn dir) in
      let node =
        ensure_child_dir parent (Path.Local.basename dir |> Filename.to_string)
      in
      Path.Local.Table.set b.dirs dir node;
      node)
;;

let resolve_parent_and_name (b : trie_builder) rel =
  let prefix = b.last_prefix in
  let prefix_len = String.length prefix in
  let rel_len = String.length rel in
  if
    prefix_len > 0
    && rel_len > prefix_len
    && String.starts_with ~prefix rel
    && is_valid_entry_name_slice rel ~pos:prefix_len ~len:(rel_len - prefix_len)
  then (
    let name = String.sub rel ~pos:prefix_len ~len:(rel_len - prefix_len) in
    Ok (b.last_dir, name))
  else
    let open Result.O in
    let* local = parse_rel_path ~allow_empty:false rel in
    let parent = Path.Local.parent_exn local in
    let name = Path.Local.basename local |> Filename.to_string in
    let node = ensure_dir_local b parent in
    if not (Path.Local.is_root parent)
    then (
      b.last_prefix <- Path.Local.to_string parent ^ "/";
      b.last_dir <- node);
    Ok (node, name)
;;

let record_blob blobs_tbl digest source =
  if not (Digest.Tbl.mem blobs_tbl digest)
  then Digest.Tbl.add blobs_tbl digest { digest; source }
;;

let add_input_dirs b input_dirs =
  let open Result.O in
  Result.List.iter input_dirs ~f:(fun rel ->
    let* local = parse_rel_path ~allow_empty:true rel in
    ignore (ensure_dir_local b local : trie_dir);
    Ok ())
;;

let add_input_inlines blobs_tbl b input_inlines =
  let module Inline_file = Dune_rpc.Private.Remote_action.Inline_file in
  let open Result.O in
  Result.List.iter input_inlines ~f:(fun { Inline_file.path; content; executable } ->
    let* parent, name = resolve_parent_and_name b path in
    let digest = Digest.of_string content in
    record_blob blobs_tbl digest (In_memory content);
    String.Table.set parent name (Entry_file { digest; is_executable = executable });
    Ok ())
;;

let finalize_trie blobs_tbl root =
  let rec finalize (dir : trie_dir) =
    let files = ref [] in
    let directories = ref [] in
    let symlinks = ref [] in
    String.Table.iteri dir ~f:(fun name entry ->
      match entry with
      | Entry_file { digest; is_executable } ->
        let node =
          Re.FileNode.make ~name ~digest:(Digest.to_proto digest) ~is_executable ()
        in
        files := node :: !files
      | Entry_symlink target ->
        symlinks := Re.SymlinkNode.make ~name ~target () :: !symlinks
      | Entry_dir sub ->
        let sub_digest = finalize sub in
        let node = Re.DirectoryNode.make ~name ~digest:(Digest.to_proto sub_digest) () in
        directories := node :: !directories);
    let files =
      List.sort !files ~compare:(fun (a : Re.FileNode.t) b ->
        String.compare a.name b.name)
    in
    let directories =
      List.sort !directories ~compare:(fun (a : Re.DirectoryNode.t) b ->
        String.compare a.name b.name)
    in
    let symlinks =
      List.sort !symlinks ~compare:(fun (a : Re.SymlinkNode.t) b ->
        String.compare a.name b.name)
    in
    let directory = Re.Directory.make ~files ~directories ~symlinks () in
    let encoded = encode_proto Re.Directory.to_proto directory in
    let digest = Digest.of_string encoded in
    record_blob blobs_tbl digest (In_memory encoded);
    digest
  in
  let root_digest = finalize root in
  { root_digest; blobs_tbl }
;;

let add_cached_entry blobs_tbl b (rel, entry) =
  let open Result.O in
  let* parent, name = resolve_parent_and_name b rel in
  match entry with
  | Digest_cache.Cached_file { source; digest; is_executable } ->
    record_blob blobs_tbl digest (On_disk source);
    String.Table.set parent name (Entry_file { digest; is_executable });
    Ok ()
  | Cached_symlink target ->
    String.Table.set parent name (Entry_symlink target);
    Ok ()
;;

let try_build_of_inputs_cached
      ~digest_cache
      ~output_root
      ~input_dirs
      ~input_files
      ~input_copies
      ~input_inlines
  =
  match
    Digest_cache.find_all_paths digest_cache ~output_root ~input_files ~input_copies
  with
  | None -> None
  | Some (resolved_files, resolved_copies) ->
    let open Result.O in
    let estimated_blobs = List.length input_files + List.length input_copies + 16 in
    let blobs_tbl : blob Digest.Tbl.t = Digest.Tbl.create estimated_blobs in
    let b = create_trie_builder () in
    let res =
      let* () = add_input_dirs b input_dirs in
      let* () = Result.List.iter resolved_files ~f:(add_cached_entry blobs_tbl b) in
      let* () = Result.List.iter resolved_copies ~f:(add_cached_entry blobs_tbl b) in
      let* () = add_input_inlines blobs_tbl b input_inlines in
      Ok (finalize_trie blobs_tbl b.root)
    in
    Some res
;;

let build_of_inputs
      ~digest_cache
      ~output_root
      ~input_dirs
      ~input_files
      ~input_copies
      ~input_inlines
  =
  let open Result.O in
  let estimated_blobs = List.length input_files + List.length input_copies + 16 in
  let blobs_tbl : blob Digest.Tbl.t = Digest.Tbl.create estimated_blobs in
  let record digest source = record_blob blobs_tbl digest source in
  let rec walk_host_dir ancestors (target_dir : trie_dir) host_dir =
    match Readdir.read_directory_with_kinds host_dir with
    | Error (err, syscall, arg) -> raise (Unix.Unix_error (err, syscall, arg))
    | Ok entries ->
      List.iter entries ~f:(fun (fname, kind) ->
        let name = Filename.to_string fname in
        let full = Filename.append host_dir fname in
        match (kind : File_kind.t) with
        | S_REG | S_DIR | S_LNK ->
          (match Unix.stat full with
           | { Unix.st_kind = Unix.S_REG; _ } as st ->
             let digest = Digest_cache.digest_file digest_cache full st in
             record digest (On_disk full);
             let is_executable = is_executable_mode st.st_perm in
             String.Table.set target_dir name (Entry_file { digest; is_executable })
           | { Unix.st_kind = Unix.S_DIR; _ } as st ->
             let key = st.st_dev, st.st_ino in
             if
               List.exists ancestors ~f:(fun (d, i) ->
                 Int.equal d st.st_dev && Int.equal i st.st_ino)
             then (
               match kind with
               | S_LNK ->
                 let target = Unix.readlink full in
                 String.Table.set target_dir name (Entry_symlink target)
               | _ -> ())
             else (
               let sub = ensure_child_dir target_dir name in
               walk_host_dir (key :: ancestors) sub full)
           | _ | (exception Unix.Unix_error _) ->
             (match kind with
              | S_LNK ->
                let target = Unix.readlink full in
                String.Table.set target_dir name (Entry_symlink target)
              | _ -> ()))
        | _ -> ())
  in
  let b = create_trie_builder () in
  let add_uncached_host_path ~path ~source =
    let* parent, name = resolve_parent_and_name b path in
    match Unix.stat source with
    | { Unix.st_kind = Unix.S_REG; _ } as st ->
      let digest = Digest_cache.digest_file digest_cache source st in
      record digest (On_disk source);
      let is_executable = is_executable_mode st.st_perm in
      String.Table.set parent name (Entry_file { digest; is_executable });
      Ok ()
    | { Unix.st_kind = Unix.S_DIR; _ } as st ->
      let sub = ensure_child_dir parent name in
      walk_host_dir [ st.st_dev, st.st_ino ] sub source;
      Ok ()
    | _ | (exception Unix.Unix_error _) ->
      (match Unix.lstat source with
       | { Unix.st_kind = Unix.S_LNK; _ } ->
         let target = Unix.readlink source in
         Digest_cache.record_symlink digest_cache ~path:source target;
         String.Table.set parent name (Entry_symlink target);
         Ok ()
       | _ | (exception Unix.Unix_error _) ->
         Result.errorf "cannot stat input path %S" source)
  in
  let resolved_files, resolved_copies =
    Digest_cache.find_paths_batch digest_cache ~output_root ~input_files ~input_copies
  in
  let* () = add_input_dirs b input_dirs in
  let* () =
    Result.List.iter resolved_files ~f:(fun (rel, cached) ->
      match cached with
      | Some entry -> add_cached_entry blobs_tbl b (rel, entry)
      | None -> add_uncached_host_path ~path:rel ~source:(Filename.concat output_root rel))
  in
  let* () =
    Result.List.iter resolved_copies ~f:(fun (rel, source, cached) ->
      match cached with
      | Some entry -> add_cached_entry blobs_tbl b (rel, entry)
      | None -> add_uncached_host_path ~path:rel ~source)
  in
  let* () = add_input_inlines blobs_tbl b input_inlines in
  Ok (finalize_trie blobs_tbl b.root)
;;

let validate_directory_entries (dir : Re.Directory.t) =
  let open Result.O in
  let seen = String.Table.create 16 in
  let check_name name =
    let* name = validate_entry_name name in
    if String.Table.mem seen name
    then Result.errorf "duplicate REAPI directory entry %S" name
    else (
      String.Table.set seen name ();
      Ok ())
  in
  let* () =
    Result.List.iter dir.files ~f:(fun (f : Re.FileNode.t) -> check_name f.name)
  in
  let* () =
    Result.List.iter dir.symlinks ~f:(fun (s : Re.SymlinkNode.t) -> check_name s.name)
  in
  Result.List.iter dir.directories ~f:(fun (d : Re.DirectoryNode.t) -> check_name d.name)
;;

let index_tree_children (tree : Re.Tree.t) =
  let dirs : Re.Directory.t Digest.Tbl.t = Digest.Tbl.create 16 in
  List.iter tree.children ~f:(fun (dir : Re.Directory.t) ->
    let digest = Digest.of_string (encode_proto Re.Directory.to_proto dir) in
    Digest.Tbl.replace dirs digest dir);
  dirs
;;

let collect_tree_file_digests ~fetch_directory (tree : Re.Tree.t) =
  let open Lwt.Syntax in
  let dirs = index_tree_children tree in
  let file_digests = ref [] in
  let rec visit ancestors (dir : Re.Directory.t) =
    match validate_directory_entries dir with
    | Error msg -> Lwt.return_error (`Proto msg)
    | Ok () ->
      let collect_files =
        Result.List.iter
          dir.files
          ~f:(fun ({ Re.FileNode.name; digest; _ } : Re.FileNode.t) ->
            match digest with
            | None -> Result.errorf "REAPI FileNode %S missing digest" name
            | Some d ->
              file_digests := Digest.of_proto d :: !file_digests;
              Ok ())
      in
      (match collect_files with
       | Error msg -> Lwt.return_error (`Proto msg)
       | Ok () ->
         let rec visit_subdirs = function
           | [] -> Lwt.return_ok ()
           | ({ Re.DirectoryNode.name; digest } : Re.DirectoryNode.t) :: rest ->
             (match digest with
              | None ->
                Lwt.return_error
                  (`Proto (Printf.sprintf "REAPI DirectoryNode %S missing digest" name))
              | Some proto_d ->
                let d = Digest.of_proto proto_d in
                if List.exists ancestors ~f:(Digest.equal d)
                then
                  Lwt.return_error
                    (`Proto
                        (Printf.sprintf
                           "cyclic REAPI Directory reference %S (%s)"
                           name
                           (Digest.to_string d)))
                else
                  let* sub_res =
                    match Digest.Tbl.find_opt dirs d with
                    | Some sub_dir -> Lwt.return_ok sub_dir
                    | None ->
                      let+ fetched = fetch_directory d in
                      (match fetched with
                       | Ok sub_dir ->
                         Digest.Tbl.replace dirs d sub_dir;
                         Ok sub_dir
                       | Error e -> Error (`Fetch e))
                  in
                  (match sub_res with
                   | Error _ as e -> Lwt.return e
                   | Ok sub_dir ->
                     let* r = visit (d :: ancestors) sub_dir in
                     (match r with
                      | Error _ as e -> Lwt.return e
                      | Ok () -> visit_subdirs rest)))
         in
         visit_subdirs dir.directories)
  in
  match tree.root with
  | None -> Lwt.return_ok ([], dirs)
  | Some root ->
    let root_digest = Digest.of_string (encode_proto Re.Directory.to_proto root) in
    let+ res = visit [ root_digest ] root in
    Result.map res ~f:(fun () -> !file_digests, dirs)
;;

let materialize_tree_sync ?digest_cache ~dest_dir ~dirs ~blobs (tree : Re.Tree.t) =
  let open Result.O in
  let rec write_dir ancestors path (dir : Re.Directory.t) =
    let* () = validate_directory_entries dir in
    mkdir_p path;
    let* () =
      Result.List.iter
        dir.files
        ~f:(fun ({ Re.FileNode.name; digest; is_executable; _ } : Re.FileNode.t) ->
          let* proto_d =
            match digest with
            | None -> Result.errorf "REAPI FileNode %S missing digest" name
            | Some d -> Ok d
          in
          let d = Digest.of_proto proto_d in
          let* contents =
            match Digest.Tbl.find_opt blobs d with
            | Some data -> Ok data
            | None ->
              Result.errorf
                "missing prefetched blob for %S (%s)"
                name
                (Digest.to_string d)
          in
          let perm = file_perm ~executable:is_executable in
          write_file_raw
            ?digest_cache
            ~digest:d
            ~path:(Filename.concat path name)
            ~perm
            contents;
          Ok ())
    in
    let* () =
      Result.List.iter
        dir.directories
        ~f:(fun ({ Re.DirectoryNode.name; digest } : Re.DirectoryNode.t) ->
          let* proto_d =
            match digest with
            | None -> Result.errorf "REAPI DirectoryNode %S missing digest" name
            | Some d -> Ok d
          in
          let d = Digest.of_proto proto_d in
          if List.exists ancestors ~f:(Digest.equal d)
          then
            Result.errorf
              "cyclic REAPI Directory reference %S (%s)"
              name
              (Digest.to_string d)
          else
            let* sub_dir =
              match Digest.Tbl.find_opt dirs d with
              | Some sub_dir -> Ok sub_dir
              | None ->
                Result.errorf "missing REAPI Directory %S (%s)" name (Digest.to_string d)
            in
            write_dir (d :: ancestors) (Filename.concat path name) sub_dir)
    in
    List.iter
      dir.symlinks
      ~f:(fun ({ Re.SymlinkNode.name; target; _ } : Re.SymlinkNode.t) ->
        let link_path = Filename.concat path name in
        Fpath.rm_rf link_path;
        Unix.symlink target link_path);
    Ok ()
  in
  match tree.root with
  | None ->
    mkdir_p dest_dir;
    Ok ()
  | Some root ->
    let root_digest = Digest.of_string (encode_proto Re.Directory.to_proto root) in
    write_dir [ root_digest ] dest_dir root
;;

let materialize_tree ?digest_cache ~dest_dir ~fetch_blobs (tree : Re.Tree.t) =
  let open Lwt.Syntax in
  let fetch_directory d =
    let+ res = fetch_blobs [ d ] in
    match res with
    | Error msg -> Error msg
    | Ok tbl ->
      (match Digest.Tbl.find_opt tbl d with
       | None -> Result.errorf "missing REAPI Directory blob %s" (Digest.to_string d)
       | Some bytes ->
         (match Ocaml_protoc_plugin.Reader.create bytes |> Re.Directory.from_proto with
          | Ok dir -> Ok dir
          | Error err ->
            Result.errorf
              "failed to decode REAPI Directory %s: %s"
              (Digest.to_string d)
              (Ocaml_protoc_plugin.Result.show_error err)))
  in
  let* collected = collect_tree_file_digests ~fetch_directory tree in
  match collected with
  | Error (`Proto msg | `Fetch msg) -> Lwt.return_error msg
  | Ok (file_digests, dirs) ->
    let+ fetched = fetch_blobs file_digests in
    (match fetched with
     | Error _ as e -> e
     | Ok blobs -> materialize_tree_sync ?digest_cache ~dest_dir ~dirs ~blobs tree)
;;
