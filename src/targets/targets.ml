open Import

let immutable_path_set_of_set set =
  if Path.Build.Set.is_empty set
  then Path.Build.Array.Set.empty
  else Path.Build.Set.to_list set |> Path.Build.Array.Set.of_sorted_list
;;

(* CR-someday amokhov: Most of these records will have [dir = empty]. We might
   want to somehow optimise for the common case, e.g. by switching to a sum type
   with the [Files_only] constructor. It's best not to expose the current
   representation so we can easily change it in future. *)
type t =
  { files : Path.Build.Array.Set.t
  ; dirs : Path.Build.Array.Set.t
  }

module File = struct
  let create file =
    { files = Path.Build.Array.Set.singleton file; dirs = Path.Build.Array.Set.empty }
  ;;
end

module Files = struct
  let create files =
    { files = immutable_path_set_of_set files; dirs = Path.Build.Array.Set.empty }
  ;;
end

let create ~files ~dirs =
  { files = immutable_path_set_of_set files; dirs = immutable_path_set_of_set dirs }
;;

let empty = { files = Path.Build.Array.Set.empty; dirs = Path.Build.Array.Set.empty }

let is_empty { files; dirs } =
  Path.Build.Array.Set.is_empty files && Path.Build.Array.Set.is_empty dirs
;;

let combine x y =
  if Stdlib.(x == y)
  then x
  else if Stdlib.(x == empty)
  then y
  else if Stdlib.(y == empty)
  then x
  else if is_empty x
  then y
  else if is_empty y
  then x
  else (
    let { files = x_files; dirs = x_dirs } = x in
    let { files = y_files; dirs = y_dirs } = y in
    let files = Path.Build.Array.Set.union x_files y_files in
    let dirs = Path.Build.Array.Set.union x_dirs y_dirs in
    if Stdlib.(files == x_files && dirs == x_dirs)
    then x
    else if Stdlib.(files == y_files && dirs == y_dirs)
    then y
    else { files; dirs })
;;

let head { files; dirs } =
  match Path.Build.Array.Set.choose files with
  | Some _ as target -> target
  | None -> Path.Build.Array.Set.choose dirs
;;

let to_dyn { files; dirs } =
  Dyn.Record
    [ "files", Path.Build.Array.Set.to_dyn files
    ; "dirs", Path.Build.Array.Set.to_dyn dirs
    ]
;;

let all { files; dirs } =
  Path.Build.Array.Set.to_list files @ Path.Build.Array.Set.to_list dirs
;;

let iter { files; dirs } ~file ~dir =
  Path.Build.Array.Set.iter files ~f:file;
  Path.Build.Array.Set.iter dirs ~f:dir
;;

module Validated = struct
  (* CR-soon amokhov: Represent these path sets more efficiently, e.g., by a map from the
     parent directory to the corresponding [Filename.Set.t] so that [target_names_in_dir]
     could be implemented without traversing the whole set. *)
  type nonrec t =
    { root : Path.Build.t
    ; files : Filename.Set.t
    ; dirs : Filename.Set.t
    }

  let file path =
    { root = Path.Build.parent_exn path
    ; files = Filename.Set.singleton (Path.Build.basename path)
    ; dirs = Filename.Set.empty
    }
  ;;

  let iter { root; files; dirs } ~file ~dir =
    Filename.Set.iter files ~f:(fun fn -> file (Path.Build.relative_fname root fn));
    Filename.Set.iter dirs ~f:(fun dn -> dir (Path.Build.relative_fname root dn))
  ;;

  let fold { root; files; dirs } ~init ~file ~dir =
    let acc =
      Filename.Set.fold files ~init ~f:(fun fn ->
        file (Path.Build.relative_fname root fn))
    in
    Filename.Set.fold dirs ~init:acc ~f:(fun dn ->
      dir (Path.Build.relative_fname root dn))
  ;;

  let head { root; files; dirs } =
    let name =
      match Filename.Set.choose files with
      | Some name -> name
      | None ->
        (match Filename.Set.choose dirs with
         | Some name -> name
         | None -> assert false)
    in
    Path.Build.relative_fname root name
  ;;

  let to_dyn { root; files; dirs } =
    Dyn.Record
      [ "root", Path.Build.to_dyn root
      ; "files", Filename.Set.to_dyn files
      ; "dirs", Filename.Set.to_dyn dirs
      ]
  ;;
end

module Validation_result = struct
  type t =
    | Valid of Validated.t
    | No_targets
    | Inconsistent_parent_dir
    | File_and_directory_target_with_the_same_name of Path.Build.t
end

let validate { files; dirs } =
  let first = Path.Build.Array.Set.choose files in
  if Path.Build.Array.Set.length files = 1 && Path.Build.Array.Set.is_empty dirs
  then (
    let first = Option.value_exn first in
    Validation_result.Valid (Validated.file first))
  else (
    let first =
      match first with
      | Some _ as first -> first
      | None -> Path.Build.Array.Set.choose dirs
    in
    match first with
    | None -> Validation_result.No_targets
    | Some first ->
      let root = Path.Build.parent_exn first in
      let exception Invalid of Validation_result.t in
      (try
         let files =
           Path.Build.Array.Set.fold files ~init:Filename.Set.empty ~f:(fun path names ->
             if Path.Build.equal root (Path.Build.parent_exn path)
             then Filename.Set.add names (Path.Build.basename path)
             else raise_notrace (Invalid Inconsistent_parent_dir))
         in
         let dirs =
           Path.Build.Array.Set.fold dirs ~init:Filename.Set.empty ~f:(fun path names ->
             if Path.Build.equal root (Path.Build.parent_exn path)
             then (
               let name = Path.Build.basename path in
               if Filename.Set.mem files name
               then
                 raise_notrace
                   (Invalid (File_and_directory_target_with_the_same_name path))
               else Filename.Set.add names name)
             else raise_notrace (Invalid Inconsistent_parent_dir))
         in
         Valid { Validated.root; files; dirs }
       with
       | Invalid result -> result))
;;

module Produced = struct
  (** All file and directory names are relative to the root (['a t]). *)
  type 'a dir_contents =
    { files : 'a Filename.Array.Map.t (* mapping file name -> 'a *)
    ; subdirs : 'a dir_contents Filename.Array.Map.t
      (* mapping directory name -> 'a dir_contents *)
    }

  let is_empty_dir_conts { files; subdirs } =
    Filename.Array.Map.is_empty files && Filename.Array.Map.is_empty subdirs
  ;;

  type 'a t =
    { root : Path.Build.t
    ; contents : 'a dir_contents
    }

  let head { root; contents = { files; subdirs } } =
    let basename =
      match Filename.Array.Map.choose_key files with
      | Some x -> x
      | None -> Filename.Array.Map.choose subdirs |> Option.value_exn |> fst
    in
    Path.Build.relative_fname root basename
  ;;

  let equal
        { root = root1; contents = contents1 }
        { root = root2; contents = contents2 }
        ~equal
    =
    let rec eq_aux { files = files1; subdirs = dirs1 } { files = files2; subdirs = dirs2 }
      =
      Filename.Array.Map.equal files1 files2 ~equal
      && Filename.Array.Map.equal dirs1 dirs2 ~equal:eq_aux
    in
    Path.Build.equal root1 root2 && eq_aux contents1 contents2
  ;;

  module Error = struct
    type t =
      | Missing_dir of Path.Build.t
      | Empty_dir of Path.Build.t
      | Unreadable_dir of Path.Build.t * Unix_error.Detailed.t
      | Unsupported_file of Path.Build.t * File_kind.t

    let message = function
      | Missing_dir dir ->
        [ Pp.textf
            "Rule failed to produce directory %S"
            (Path.Build.drop_build_context_maybe_sandboxed_exn dir
             |> Path.Source.to_string_maybe_quoted)
        ]
      | Empty_dir dir ->
        [ Pp.textf
            "Rule produced directory %S that contains no files nor non-empty \
             subdirectories"
            (Path.Build.drop_build_context_maybe_sandboxed_exn dir
             |> Path.Source.to_string_maybe_quoted)
        ]
      | Unreadable_dir (dir, (unix_error, _, _)) ->
        [ Pp.textf
            "Rule produced unreadable directory %S"
            (Path.Build.drop_build_context_maybe_sandboxed_exn dir
             |> Path.Source.to_string_maybe_quoted)
        ; Pp.verbatim (Unix.error_message unix_error)
        ]
      | Unsupported_file (file, kind) ->
        [ Pp.textf
            "Rule produced file %S with unrecognised kind %S"
            (Path.Build.drop_build_context_maybe_sandboxed_exn file
             |> Path.Source.to_string_maybe_quoted)
            (File_kind.to_string kind)
        ]
    ;;

    let to_string_hum = function
      | Missing_dir _ -> "missing directory"
      | Empty_dir _ -> "empty directory"
      | Unreadable_dir (_, unix_error) -> Unix_error.Detailed.to_string_hum unix_error
      | Unsupported_file _ -> "unsupported file kind"
    ;;
  end

  type 'a dir_contents_builder =
    { builder_files : 'a Filename.Map.t
    ; builder_subdirs : 'a dir_contents_builder Filename.Map.t
    }

  let empty_builder =
    { builder_files = Filename.Map.empty; builder_subdirs = Filename.Map.empty }
  ;;

  let rec dir_contents_of_builder { builder_files; builder_subdirs } =
    { files = Filename.Map.to_list builder_files |> Filename.Array.Map.of_sorted_list_exn
    ; subdirs =
        Filename.Map.to_list_map builder_subdirs ~f:(fun name contents ->
          name, dir_contents_of_builder contents)
        |> Filename.Array.Map.of_sorted_list_exn
    }
  ;;

  let of_files root (files : 'a option Path.Local.Map.t) : 'a t =
    let rec aux mb_payload contents path =
      match path, mb_payload with
      | [], _ ->
        Code_error.raise
          "Targets.Produced.of_files: path explosion failed on root"
          [ "files", Path.Local.Map.to_dyn Dyn.opaque files ]
      | [ final ], Some payload ->
        { contents with
          builder_files = Filename.Map.add_exn contents.builder_files final payload
        }
      | [ final ], None ->
        { contents with
          builder_subdirs =
            Filename.Map.add_exn contents.builder_subdirs final empty_builder
        }
      | parent :: rest, _ ->
        let builder_subdirs =
          Filename.Map.update contents.builder_subdirs parent ~f:(fun contents_opt ->
            Some (aux mb_payload (Option.value contents_opt ~default:empty_builder) rest))
        in
        { contents with builder_subdirs }
    in
    let contents =
      Path.Local.Map.foldi files ~init:empty_builder ~f:(fun file mb_payload contents ->
        let parent = Path.Local.parent_exn file in
        if Path.Local.is_root parent
        then (
          let file = Path.Local.basename file in
          match mb_payload with
          | Some payload ->
            { contents with
              builder_files = Filename.Map.add_exn contents.builder_files file payload
            }
          | None ->
            { contents with
              builder_subdirs =
                Filename.Map.add_exn contents.builder_subdirs file empty_builder
            })
        else aux mb_payload contents (Path.Local.explode file))
    in
    { root; contents = dir_contents_of_builder contents }
  ;;

  (** The call sites ensure that [dir = Path.Build.append_local validated.root local].
      No need for [local] actually... *)
  let contents_of_dir ~file_f (dir : Path.Build.t) : ('a dir_contents, Error.t) result =
    let exception Traverse_error of Error.t in
    let root = dir in
    let on_file ~dir fname acc =
      match
        file_f
          (let dir_build = Path.Build.relative root dir in
           Path.Local.relative_fname (Path.Build.local dir_build) fname)
      with
      | None -> acc
      | Some payload ->
        let key =
          Path.Local.relative_fname (Path.Local.relative Path.Local.root dir) fname
        in
        Path.Local.Map.set acc key (Some payload)
    in
    let on_dir ~dir fname acc =
      let key =
        Path.Local.relative_fname (Path.Local.relative Path.Local.root dir) fname
      in
      Path.Local.Map.set acc key None
    in
    let on_error ~dir err _acc =
      let dir = Path.Build.relative root dir in
      raise_notrace
        (Traverse_error
           (match err with
            | Unix.ENOENT, _, _ -> Missing_dir dir
            | _ -> Unreadable_dir (dir, err)))
    in
    try
      let entries =
        Fpath.traverse
          ~dir:(Path.Build.to_string root)
          ~init:Path.Local.Map.empty
          ~on_file
          ~on_dir
          ~on_other:
            (`Call
                (fun ~dir fname kind _ ->
                  let path =
                    Path.Build.relative_fname (Path.Build.relative root dir) fname
                  in
                  raise_notrace (Traverse_error (Unsupported_file (path, kind)))))
          ~on_symlink:(`Call (fun ~dir fname acc -> on_file ~dir fname acc, None))
          ~on_error:(`Call on_error)
          ()
      in
      Ok (of_files root entries).contents
    with
    | Traverse_error err -> Error err
  ;;

  let of_validated (validated : Validated.t) =
    let open Result.O in
    let files =
      Filename.Set.to_list validated.files
      |> Filename.Array.Set.of_sorted_list
      |> Filename.Array.Map.of_set ~f:(fun (_ : Filename.t) -> ())
    in
    let+ subdirs =
      Filename.Set.to_list validated.dirs
      |> Result.List.map ~f:(fun dir_name ->
        let dir = Path.Build.relative_fname validated.root dir_name in
        let* contents = contents_of_dir ~file_f:(fun _ -> Some ()) dir in
        if is_empty_dir_conts contents
        then Error (Empty_dir dir)
        else Ok (dir_name, contents))
    in
    { root = validated.root
    ; contents = { files; subdirs = Filename.Array.Map.of_sorted_list_exn subdirs }
    }
  ;;

  let find_any { root; contents } name =
    let open Option.O in
    let rec aux path { files; subdirs } = function
      | [] ->
        Code_error.raise
          "Targets.Produced.find_any: path explosion failed on root"
          [ "name", Path.Build.to_dyn name ]
      | [ final ] ->
        (match Filename.Array.Map.find files final with
         | Some payload -> Some (Left payload)
         | None ->
           (* The order shouldn't matter, it's not possible to have both a file
              and a directory with the exact same path and name. *)
           let+ contents = Filename.Array.Map.find subdirs final in
           Right contents)
      | parent :: rest ->
        let path = Path.Local.relative_fname path parent in
        let* subdir = Filename.Array.Map.find subdirs parent in
        aux path subdir rest
    in
    let root = Path.Build.local root in
    let* path = Path.Local.descendant (Path.Build.local name) ~of_:root in
    aux root contents (Path.Local.explode path)
  ;;

  let mem_any t name = Option.is_some (find_any t name)

  let find t name =
    match find_any t name with
    | Some (Left found) -> Some found
    | Some (Right _) | None -> None
  ;;

  let mem t name = Option.is_some (find t name)

  let find_dir t name =
    match find_any t name with
    | Some (Right found) -> Some found.files
    | Some (Left _) | None -> None
  ;;

  let mem_dir t name = Option.is_some (find_dir t name)

  let exists { contents; root = _ } ~f =
    let rec aux { files; subdirs } =
      Filename.Array.Map.exists files ~f || Filename.Array.Map.exists subdirs ~f:aux
    in
    aux contents
  ;;

  let all_files_seq { contents; root = _ } =
    let rec aux path { files; subdirs } =
      Seq.append
        (Filename.Array.Map.to_seq files
         |> Seq.map ~f:(fun (file_name, payload) ->
           Path.Local.relative_fname path file_name, payload))
        (Seq.concat
           (Filename.Array.Map.to_seq subdirs
            |> Seq.map ~f:(fun (dir_name, subdir_contents) ->
              aux (Path.Local.relative_fname path dir_name) subdir_contents)))
    in
    aux Path.Local.root contents
  ;;

  let all_dirs_seq { contents; root = _ } =
    let rec aux path { subdirs; files = _ } =
      Seq.concat
        (Filename.Array.Map.to_seq subdirs
         |> Seq.map ~f:(fun (dir_name, dir_contents) ->
           let dir = Path.Local.relative_fname path dir_name in
           Seq.cons dir (aux dir dir_contents)))
    in
    aux Path.Local.root contents
  ;;

  (* All traversal functions in this module follow the same order:
     - top-level files are processed.
     - top-level directories are processed, if applicable.
     - the content of the directories is then processed recursively.

     This explains why [root] is usually ignored and replaced by [Path.Local.root = .]:
     we don't want to process the root directory itself.
  *)

  let foldi { contents; root = _ } ~init ~f =
    let rec aux path { files; subdirs } acc =
      let acc' =
        Filename.Array.Map.foldi files ~init:acc ~f:(fun file_name payload acc ->
          let file = Path.Local.relative_fname path file_name in
          f file (Some payload) acc)
      in
      Filename.Array.Map.foldi subdirs ~init:acc' ~f:(fun dir_name dir_contents acc ->
        let dir = Path.Local.relative_fname path dir_name in
        let acc' = f dir None acc in
        aux dir dir_contents acc')
    in
    aux Path.Local.root contents init
  ;;

  let iteri_dir_contents contents ~f ~d =
    let rec aux path { files; subdirs } =
      Filename.Array.Map.iteri files ~f:(fun file_name payload ->
        let file = Path.Local.relative_fname path file_name in
        f file payload);
      Filename.Array.Map.iteri subdirs ~f:(fun dir_name dir_contents ->
        let dir = Path.Local.relative_fname path dir_name in
        d dir;
        aux dir dir_contents)
    in
    aux Path.Local.root contents
  ;;

  let iteri t ~f ~d = iteri_dir_contents t.contents ~f ~d

  let to_list_map t ~f =
    foldi t ~init:[] ~f:(fun path payload acc -> f path payload :: acc) |> List.rev
  ;;

  let iter_files t ~f = iteri t ~f ~d:(fun _ -> ())

  (* Slightly more efficient to not even look at the files. *)
  let iter_dirs { contents; root = _ } ~f =
    let rec aux path { subdirs; files = _ } =
      Filename.Array.Map.iteri subdirs ~f:(fun dir_name dir_contents ->
        let dir = Path.Local.relative_fname path dir_name in
        f dir;
        aux dir dir_contents)
    in
    aux Path.Local.root contents
  ;;

  let mapi { root; contents } ~f ~d =
    let rec aux path { files; subdirs } =
      let files =
        Filename.Array.Map.mapi files ~f:(fun file_name payload ->
          f (Path.Local.relative_fname path file_name) payload)
      in
      let subdirs =
        Filename.Array.Map.mapi subdirs ~f:(fun dir_name dir_contents ->
          let dir = Path.Local.relative_fname path dir_name in
          d dir;
          aux dir dir_contents)
      in
      { files; subdirs }
    in
    { root; contents = aux Path.Local.root contents }
  ;;

  let map t ~f = mapi t ~f:(fun _ payload -> f payload) ~d:(fun _ -> ())

  module Filename_traversal = Fiber.Make_parallel_map (Filename.Array.Map)

  let parallel_map { root; contents } ~f =
    let open Fiber.O in
    let rec aux path { files; subdirs } =
      let+ files, subdirs =
        Fiber.fork_and_join
          (fun () ->
             Filename_traversal.parallel_map files ~f:(fun file_name ->
               let file = Path.Local.relative_fname path file_name in
               f file))
          (fun () ->
             Filename_traversal.parallel_map subdirs ~f:(fun dir_name ->
               let dir = Path.Local.relative_fname path dir_name in
               aux dir))
      in
      { files; subdirs }
    in
    let+ contents = aux Path.Local.root contents in
    { root; contents }
  ;;

  let digest_dir_contents contents =
    let d = Digest.Manual.create () in
    let rec loop { files; subdirs } =
      Digest.Manual.int d (Filename.Array.Set.length (Filename.Array.Map.keys files));
      Filename.Array.Map.iteri files ~f:(fun name digest ->
        Digest.Manual.string d (Filename.to_string name);
        Digest.Manual.digest d digest);
      Digest.Manual.int d (Filename.Array.Set.length (Filename.Array.Map.keys subdirs));
      Filename.Array.Map.iteri subdirs ~f:(fun name contents ->
        Digest.Manual.string d (Filename.to_string name);
        loop contents)
    in
    loop contents;
    Digest.Manual.get d
  ;;

  let digest { contents = { files; subdirs } as contents; root = _ } =
    if Filename.Array.Map.is_empty subdirs
    then (
      let d = Digest.Manual.create () in
      Filename.Array.Map.iter files ~f:(Digest.Manual.digest d);
      Digest.Manual.get d)
    else digest_dir_contents contents
  ;;

  (* The odd type of [d] and [f] is due to the fact that [map_with_errors]
     is used for a variety of things, not all "map-like". *)
  let map_with_errors_fiber
        ?(d : (Path.Build.t -> (unit, 'e) result) option)
        ~(f : Path.Build.t -> ('b, 'e) result Fiber.t)
        { root; contents }
    =
    let open Fiber.O in
    let errors = ref [] in
    let f path =
      let+ result = f path in
      match result with
      | Ok value -> Some value
      | Error error ->
        errors := (path, error) :: !errors;
        None
    in
    let map_files path files =
      let+ files =
        Filename.Array.Map.foldi
          files
          ~init:(Fiber.return [])
          ~f:(fun file_name _payload acc ->
            let* acc = acc in
            let path = Path.Build.relative_fname path file_name in
            let* result = f path in
            match result with
            | None -> Fiber.return acc
            | Some value -> Fiber.return ((file_name, value) :: acc))
      in
      Filename.Array.Map.of_sorted_list_exn (List.rev files)
    in
    let rec map_subdirs path subdirs =
      let+ subdirs =
        Filename.Array.Map.foldi
          subdirs
          ~init:(Fiber.return [])
          ~f:(fun dir_name dir_contents acc ->
            let* acc = acc in
            let dir = Path.Build.relative_fname path dir_name in
            let* mapped = aux dir dir_contents in
            Fiber.return ((dir_name, mapped) :: acc))
      in
      Filename.Array.Map.of_sorted_list_exn (List.rev subdirs)
    and aux path { files; subdirs } =
      let* files = map_files path files in
      let* subdirs = map_subdirs path subdirs in
      let* () =
        match d with
        | None -> Fiber.return ()
        | Some f_dir ->
          Fiber.return
            (match f_dir path with
             | Ok () -> ()
             | Error error -> errors := (path, error) :: !errors)
      in
      Fiber.return { files; subdirs }
    in
    let+ contents = aux root contents in
    let result = { root; contents } in
    match Nonempty_list.of_list !errors with
    | None -> Ok result
    | Some list -> Error list
  ;;

  (* CR-someday rgrinberg: share code with the implementation above *)
  let map_with_errors
        ?(d : (Path.Build.t -> (unit, 'e) result) option)
        ~(f : Path.Build.t -> ('b, 'e) result)
        { root; contents }
    =
    let errors = ref [] in
    let f path =
      match f path with
      | Ok s -> Some s
      | Error e ->
        errors := (path, e) :: !errors;
        None
    in
    let rec aux path { files; subdirs } =
      let files =
        Filename.Array.Map.filter_mapi files ~f:(fun file _ ->
          f (Path.Build.relative_fname path file))
      in
      let subdirs =
        Filename.Array.Map.mapi subdirs ~f:(fun dir subdirs_contents ->
          let dir = Path.Build.relative_fname path dir in
          aux dir subdirs_contents)
      in
      (match d with
       | None -> ()
       | Some f ->
         (match f path with
          | Ok () -> ()
          | Error e -> errors := (path, e) :: !errors));
      { files; subdirs }
    in
    let result = { root; contents = aux root contents } in
    match Nonempty_list.of_list !errors with
    | None -> Ok result
    | Some list -> Error list
  ;;

  let to_dyn { root; contents } =
    let rec aux { files; subdirs } =
      Dyn.record
        [ "files", Filename.Array.Map.to_dyn Dyn.opaque files
        ; "dirs", Filename.Array.Map.to_dyn aux subdirs
        ]
    in
    Dyn.record [ "root", Path.Build.to_dyn root; "contents", aux contents ]
  ;;
end
