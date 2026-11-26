open Import
open Memo.O

module Dirs_visited : sig
  (** Unique set of all directories visited *)
  type t

  val singleton : Path.Source.t -> Dir_contents.File.t -> t
  val empty : t
  val add : t -> Path.Source.t -> Dir_contents.File.t -> t
end = struct
  type t = Path.Source.t Dir_contents.File.Map.t

  let empty = Dir_contents.File.Map.empty
  let singleton path file = Dir_contents.File.Map.singleton file path

  let add (t : t) (path : Path.Source.t) file =
    if Sys.win32
    then t
    else
      Dir_contents.File.Map.update t file ~f:(function
        | None -> Some path
        | Some first_path ->
          User_error.raise
            [ Pp.textf
                "Path %s has already been scanned. Cannot scan it again through symlink \
                 %s"
                (Path.Source.to_string_maybe_quoted first_path)
                (Path.Source.to_string_maybe_quoted path)
            ])
  ;;
end

module Dir0 = struct
  module Vcs = struct
    type nonrec t =
      | This of Vcs.t
      | Ancestor_vcs

    let get_vcs ~default:vcs ~readdir ~path =
      match
        Vcs.Kind.of_dir_contents
          ~files:(Dir_contents.files readdir)
          ~dirs:(Dir_contents.dirs readdir)
      with
      | None -> vcs
      | Some kind -> This { Vcs.kind; root = Source_tree_file.Dir.path path }
    ;;
  end

  type t =
    { path : Source_tree_file.Dir.t
    ; status : Source_dir_status.t
    ; files : Filename.Array.Set.t
    ; sub_dirs : sub_dir Filename.Array.Map.t
    ; dune_file : Dune_file.t option
    ; project : Dune_project.t
    ; vcs : Vcs.t
    }

  and sub_dir =
    { sub_dir_status : Source_dir_status.t
    ; sub_dir_as_t : t Memo.t
    }

  let rec to_dyn { path; status; files; dune_file; sub_dirs; vcs = _; project = _ } =
    Dyn.record
      [ "path", Path.to_dyn (Source_tree_file.Dir.path path)
      ; "status", Source_dir_status.to_dyn status
      ; "files", Dyn.Set (Filename.Array.Set.to_list_map files ~f:Filename.to_dyn)
      ; ( "sub_dirs"
        , Dyn.Map
            (Filename.Array.Map.to_list_map sub_dirs ~f:(fun name sub_dir ->
               Filename.to_dyn name, dyn_of_sub_dir sub_dir)) )
      ; ("dune_file", Dyn.(option opaque dune_file))
      ]

  and dyn_of_sub_dir { sub_dir_status; sub_dir_as_t = _ } =
    Dyn.record [ "status", Source_dir_status.to_dyn sub_dir_status ]
  ;;

  let path t = Option.value_exn (Source_tree_file.Dir.as_workspace t.path)
  let status t = t.status
  let filenames t = t.files
  let sub_dirs t = t.sub_dirs
  let dune_file t = t.dune_file
  let project t = t.project
  let sub_dir_names t = Filename.Array.Map.keys t.sub_dirs
  let sub_dir_as_t (s : sub_dir) = s.sub_dir_as_t
end

module Physical_input = struct
  type t =
    { default_vcs : Dir0.Vcs.t
    ; path : Source_tree_file.Dir.t
    ; basename : Filename.t
    ; dirs_visited : Dirs_visited.t
    ; dune_file : Dune_file.t option
    ; status : Source_dir_status.t
    ; project : Dune_project.t
    ; gitignore : Gitignore.Stack.t
    }

  let repr =
    Repr.view Path.Local.repr ~to_:(fun { path; _ } ->
      Source_tree_file.Dir.source_path path)
  ;;

  let to_dyn = Repr.to_dyn repr
end

module Virtual_input = struct
  type t =
    { parent_dir : Source_tree_file.Dir.t
    ; basename : Filename.t
    ; dune_file : Dune_file.t option
    ; status : Source_dir_status.t
    ; project : Dune_project.t
    }

  let repr =
    Repr.view Path.Local.repr ~to_:(fun { parent_dir; basename; _ } ->
      Path.Local.relative_fname (Source_tree_file.Dir.source_path parent_dir) basename)
  ;;

  let to_dyn = Repr.to_dyn repr
end

let eval_status ~status_map ~(parent_status : Source_dir_status.t) dir
  : Source_dir_status.t option
  =
  match Source_dir_status.Per_dir.status status_map ~dir with
  | Ignored -> None
  | Status status ->
    Some
      (match parent_status, status with
       | Data_only, _ -> Data_only
       | Vendored, Normal -> Vendored
       | _, _ -> status)
;;

(* A package's source read as data keeps the directories whose names start
   with [.] or [_], which Dune does not treat as sources: its recipe may need
   them. *)
let every_sub_dir =
  Source_dir_status.Spec.create
    { normal = Some (Loc.none, Predicate_lang.true_); data_only = None; vendored = None }
;;

let error_unable_to_load ~path unix_error =
  User_error.raise
    [ Pp.textf "Unable to load source %s." (Path.Source.to_string_maybe_quoted path)
    ; Unix_error.Detailed.pp_reason unix_error
    ]
;;

let gitignore_filename = Filename.of_string ".gitignore" |> Option.value_exn

let load_gitignore_memo =
  Memo.create
    "source-tree-gitignore"
    ~input:(module Path.Source)
    ~cutoff:Gitignore.equal
    (fun path -> Fs_memo.file_contents (In_source_dir path) >>| Gitignore.parse)
;;

let extend_gitignore ~project ~dir ~files stack =
  if not (Dune_project.gitignore project)
  then Memo.return Gitignore.Stack.empty
  else if Filename.Array.Set.mem files gitignore_filename
  then (
    let file = Source_tree_file.Dir.file dir gitignore_filename in
    (match Source_tree_file.File.as_workspace file with
     | Some path -> Memo.exec load_gitignore_memo path
     | None -> Source_tree_file.File.read file >>| Option.value_exn >>| Gitignore.parse)
    >>| Gitignore.Stack.add stack)
  else Memo.return stack
;;

let rec physical
          ~project
          ~default_vcs
          ~dir
          ~dirs_visited
          ~dirs
          ~sub_dirs
          ~dune_file
          ~gitignore
          ~parent_status
  =
  let status_map =
    Source_dir_status.Spec.eval sub_dirs ~gitignore ~dirs:(Filename.Array.Map.keys dirs)
  in
  Filename.Array.Map.filter_mapi dirs ~f:(fun fn file ->
    match eval_status ~status_map ~parent_status fn with
    | None -> None
    | Some dir_status ->
      let path = Source_tree_file.Dir.file dir fn in
      let dirs_visited =
        match Source_tree_file.Dir.as_workspace path with
        | None -> dirs_visited
        | Some path -> Dirs_visited.add dirs_visited path file
      in
      let gitignore = Gitignore.Stack.descend gitignore ~dir:(Filename.to_string fn) in
      Some
        { Dir0.sub_dir_status = dir_status
        ; sub_dir_as_t =
            (Lazy.force physical_node)
              { Physical_input.default_vcs
              ; path
              ; basename = fn
              ; dirs_visited
              ; dune_file
              ; status = dir_status
              ; project
              ; gitignore
              }
            |> Memo.Node.read
        })

and virtual_ ~project ~sub_dirs ~parent_status ~dune_file ~init ~path =
  match dune_file with
  | None -> init
  | Some df ->
    (* There's no files to read for virtual directories, but we still record
       their entries *)
    let dirs = Dune_file.sub_dirnames df in
    let status_map =
      Source_dir_status.Spec.eval sub_dirs ~gitignore:Gitignore.Stack.empty ~dirs
    in
    let virtual_dirs =
      Filename.Array.Set.to_list_map dirs ~f:(fun fn ->
        match eval_status ~status_map ~parent_status fn with
        | None -> None
        | Some status ->
          if Filename.Array.Map.mem init fn
          then None
          else
            Some
              ( fn
              , { Dir0.sub_dir_status = status
                ; sub_dir_as_t =
                    (Lazy.force virtual_node)
                      { Virtual_input.parent_dir = path
                      ; basename = fn
                      ; dune_file
                      ; status
                      ; project
                      }
                    |> Memo.Node.read
                } ))
      |> List.filter_opt
      |> Filename.Array.Map.of_sorted_list_exn
    in
    Filename.Array.Map.union_left_biased init virtual_dirs

and contents
      readdir
      ~default_vcs
      ~path
      ~dune_file
      ~dirs_visited
      ~project
      ~gitignore
      ~(dir_status : Source_dir_status.t)
  =
  let files = Dir_contents.files readdir in
  let+ dune_file =
    Dune_file.load ~dir:path dir_status project ~gitignore ~files ~parent:dune_file
  in
  let files =
    let predicate =
      match dune_file with
      | None -> Dune_file.Files.default
      | Some dune_file -> Dune_file.files dune_file
    in
    Dune_file.Files.eval predicate ~gitignore ~files
  in
  let vcs = Dir0.Vcs.get_vcs ~default:default_vcs ~readdir ~path in
  let sub_dirs =
    let sub_dirs =
      match dune_file with
      | None ->
        if Source_tree_file.Dir.is_data_only_mount path
        then every_sub_dir
        else Source_dir_status.Spec.default
      | Some dune_file -> Dune_file.sub_dir_status dune_file
    in
    let dirs =
      physical
        ~default_vcs:vcs
        ~project
        ~dir:path
        ~dirs_visited
        ~dirs:(Dir_contents.dirs readdir)
        ~sub_dirs
        ~dune_file
        ~gitignore
        ~parent_status:dir_status
    in
    virtual_ ~project ~sub_dirs ~parent_status:dir_status ~dune_file ~path ~init:dirs
  in
  { Dir0.project; vcs; status = dir_status; path; files; sub_dirs; dune_file }

and find_dir_raw
      ~virtual_
      ~default_vcs
      ~dune_file
      ~status
      ~dirs_visited
      ~project
      ~gitignore
      ~path
      ~basename
  : Dir0.t Memo.t
  =
  let status =
    if Dune_project.cram project && Cram_test.is_cram_suffix basename
    then Source_dir_status.Data_only
    else status
  in
  let* readdir =
    if virtual_
    then Memo.return Dir_contents.empty
    else Source_tree_file.Dir.contents path
  in
  let* project =
    if status = Data_only
    then Memo.return project
    else (
      let files = Dir_contents.files readdir in
      let load_opam_file_with_contents =
        Dune_pkg.Opam_file.load_opam_file_with_contents
      in
      (match Source_tree_file.Dir.as_workspace path with
       | Some dir ->
         Dune_project.load
           ~dir
           ~files
           ~infer_from_opam_files:false
           ~load_opam_file_with_contents
         >>| Option.map
               ~f:(Only_packages.filter_packages_in_project ~vendored:(status = Vendored))
       | None ->
         Dune_project.gen_load
           ~read:(fun file ->
             Source_tree_file.Dir.file path (Path.Local.basename file)
             |> Source_tree_file.File.read
             >>| Option.value_exn)
           ~dir:(Source_tree_file.Dir.source_path path)
           ~display_dir:(Source_tree_file.Dir.path path)
           ~files
           ~infer_from_opam_files:false
           ~load_opam_file_with_contents
         >>| Option.map ~f:(fun project ->
           match Source_tree_file.Dir.mount_package path with
           | None -> project
           | Some (package, version) ->
             Dune_project.set_package_version project ~package ~version))
      >>| Option.value ~default:project)
  in
  let* gitignore =
    extend_gitignore ~project ~dir:path ~files:(Dir_contents.files readdir) gitignore
  in
  contents
    readdir
    ~default_vcs
    ~path
    ~dune_file
    ~dirs_visited
    ~project
    ~gitignore
    ~dir_status:status

and physical_node =
  lazy
    (Memo.node_staged
       ~name:"source-tree-sub-dir"
       ~input:(module Physical_input)
       (fun { Physical_input.default_vcs
            ; path
            ; basename
            ; dirs_visited
            ; dune_file
            ; status
            ; project
            ; gitignore
            } ->
          find_dir_raw
            ~default_vcs
            ~path
            ~basename
            ~virtual_:false
            ~dirs_visited
            ~dune_file
            ~status
            ~project
            ~gitignore)
     |> Staged.unstage)

and virtual_node =
  lazy
    (Memo.node_staged
       ~name:"source-tree-virtual-sub-dir"
       ~input:(module Virtual_input)
       (fun { Virtual_input.parent_dir; basename; dune_file; status; project } ->
          find_dir_raw
            ~default_vcs:Dir0.Vcs.Ancestor_vcs
            ~path:(Source_tree_file.Dir.file parent_dir basename)
            ~basename
            ~virtual_:true
            ~dune_file
            ~status
            ~dirs_visited:Dirs_visited.empty
            ~project
            ~gitignore:Gitignore.Stack.empty)
     |> Staged.unstage)
;;

let root =
  Memo.lazy_node ~name:"source-tree-root"
  @@ fun () ->
  let path = Path.Source.root in
  let dir_status : Source_dir_status.t = Normal in
  let* readdir =
    Dir_contents.of_source_path path
    >>| function
    | Ok dir -> dir
    | Error unix_error -> error_unable_to_load ~path unix_error
  in
  let dir = Source_tree_file.Dir.workspace path in
  let vcs = Dir0.Vcs.get_vcs ~default:Ancestor_vcs ~readdir ~path:dir in
  let* project =
    Dune_project.load
      ~dir:path
      ~files:(Dir_contents.files readdir)
      ~infer_from_opam_files:true
      ~load_opam_file_with_contents:Dune_pkg.Opam_file.load_opam_file_with_contents
    >>| (function
     | Some p -> p
     | None ->
       Dune_project.anonymous
         ~dir:(Path.Source.to_local path)
         ~display_dir:(Path.source path)
         Package_info.empty
         Package.Name.Map.empty)
    >>| Only_packages.filter_packages_in_project ~vendored:(dir_status = Vendored)
  in
  let* gitignore =
    extend_gitignore
      ~project
      ~dir
      ~files:(Dir_contents.files readdir)
      Gitignore.Stack.empty
  in
  let* dirs_visited =
    Dir_contents.File.of_source_path path
    >>| function
    | Ok file -> Dirs_visited.singleton path file
    | Error unix_error -> error_unable_to_load ~path unix_error
  in
  contents
    readdir
    ~default_vcs:vcs
    ~path:dir
    ~dune_file:None
    ~dirs_visited
    ~project
    ~gitignore
    ~dir_status
;;

let gen_find_dir =
  let rec loop on_success on_last_found components (dir : Dir0.t) =
    match components with
    | [] -> on_success dir
    | x :: xs ->
      (match Filename.Array.Map.find dir.sub_dirs x with
       | None -> on_last_found dir
       | Some dir -> dir.sub_dir_as_t >>= loop on_success on_last_found xs)
  in
  fun ~on_success ~on_last_found p ->
    Memo.Node.read root >>= loop on_success on_last_found (Path.Source.explode p)
;;

let find_dir =
  gen_find_dir
    ~on_success:(fun dir -> Memo.return (Some dir))
    ~on_last_found:(fun _ -> Memo.return None)
;;

let nearest_dir = gen_find_dir ~on_success:Memo.return ~on_last_found:Memo.return

let find_excluded_ancestor path =
  let rec loop (dir : Dir0.t) = function
    | [] -> Memo.return None
    | sub_dir :: path ->
      (match Filename.Array.Map.find dir.sub_dirs sub_dir with
       | Some sub_dir ->
         let* child = sub_dir.sub_dir_as_t in
         loop child path
       | None ->
         let path = Dir0.path dir in
         Dir_contents.of_source_path path
         >>| (function
          | Ok contents when Filename.Array.Map.mem (Dir_contents.dirs contents) sub_dir
            ->
            dir.dune_file
            |> Option.bind ~f:Dune_file.dirs_stanza_loc
            |> Option.map ~f:(fun loc -> Path.Source.relative_fname path sub_dir, loc)
          | _ -> None))
  in
  let* root = Memo.Node.read root in
  loop root (Path.Source.explode path)
;;

let root () = Memo.Node.read root
let root_dune_version () = root () >>| Dir0.project >>| Dune_project.dune_version

module Dir = struct
  include Dir0

  let source_path t = Source_tree_file.Dir.source_path t.path
  let logical_path t = Source_tree_file.Dir.path t.path
  let file t filename = Source_tree_file.Dir.file t.path filename

  let files t =
    Filename_set.create ~dir:(Source_tree_file.File.backing_path t.path) (filenames t)
  ;;

  let find_dir t path =
    let rec loop t = function
      | [] -> Memo.return (Some t)
      | name :: rest ->
        (match Filename.Array.Map.find t.sub_dirs name with
         | None -> Memo.return None
         | Some sub_dir -> sub_dir.sub_dir_as_t >>= fun t -> loop t rest)
    in
    match Path.Local.descendant path ~of_:(source_path t) with
    | None -> Memo.return None
    | Some path -> loop t (Path.Local.explode path)
  ;;

  module Make_map_reduce (M : Memo.S) (Outcome : Monoid) = struct
    open M.O

    let map_reduce =
      let rec map_reduce t ~traverse ~trace_event_name ~f =
        let must_traverse = Source_dir_status.Map.find traverse t.status in
        match must_traverse with
        | false -> M.return Outcome.empty
        | true ->
          let+ here = f t
          and+ in_sub_dirs =
            M.List.map
              (Filename.Array.Map.to_list_map t.sub_dirs ~f:(fun _ s -> s))
              ~f:(fun s ->
                let* t = M.of_memo (sub_dir_as_t s) in
                map_reduce t ~traverse ~trace_event_name ~f)
          in
          List.fold_left in_sub_dirs ~init:here ~f:Outcome.combine
      in
      let impl =
        lazy
          (match Dune_trace.global () with
           | None -> map_reduce
           | Some trace ->
             fun t ~traverse ~trace_event_name ~f ->
               let start = Time.now () in
               let+ res = map_reduce t ~traverse ~trace_event_name ~f in
               let stop = Time.now () in
               let event =
                 Dune_trace.Event.scan_source
                   ~name:trace_event_name
                   ~start
                   ~stop
                   ~dir:(Path.Source.of_local (Source_tree_file.Dir.source_path t.path))
               in
               Dune_trace.Out.emit trace event;
               res)
      in
      fun t ~traverse ~trace_event_name ~f ->
        (Lazy.force impl) t ~traverse ~trace_event_name ~f
    ;;
  end
end

let load_mounted ~loc ~logical_root ~backing_root ~data_only ~package =
  let dir =
    Source_tree_file.Dir.mounted ~loc ~logical_root ~backing_root ~data_only ~package
  in
  find_dir_raw
    ~default_vcs:Ancestor_vcs
    ~path:dir
    ~basename:(Source_tree_file.Dir.basename dir)
    ~virtual_:false
    ~dirs_visited:Dirs_visited.empty
    ~dune_file:None
    ~status:(if data_only then Data_only else Normal)
    ~gitignore:Gitignore.Stack.empty
    ~project:
      (Dune_project.anonymous
         ~dir:(Source_tree_file.Dir.source_path dir)
         ~display_dir:(Path.build logical_root)
         Package_info.empty
         Package.Name.Map.empty)
;;

let mount_root = Fdecl.create Dyn.opaque
let set_mount_root = Fdecl.set mount_root

let find_build_dir dir =
  match Dune_engine.Dpath.Target_dir.of_target dir with
  | Regular Root | Anonymous_action _ | Invalid _ -> Memo.return None
  | Regular (With_context (context, path)) ->
    (match Path.Source.split_first_component path with
     | Some (pkg, rest) when Filename.equal pkg Filename.pkg_dir_basename ->
       (Fdecl.get mount_root) context rest
       >>= (function
        | None -> Memo.return None
        | Some root -> Dir.find_dir root (Path.Source.to_local path))
     | _ -> find_dir path)
;;

module Make_map_reduce_with_progress (M : Memo.S) (Outcome : Monoid) = struct
  open M.O
  include Dir.Make_map_reduce (M) (Outcome)

  let map_reduce ~traverse ~trace_event_name ~f =
    let* root = M.of_memo (root ()) in
    let nb_path_visited = ref 0 in
    let overlay =
      Console.Status_line.add_overlay
        (Live (fun () -> Pp.textf "Scanned %i directories" !nb_path_visited))
    in
    let+ res =
      map_reduce root ~traverse ~trace_event_name ~f:(fun dir ->
        incr nb_path_visited;
        if !nb_path_visited mod 100 = 0 then Console.Status_line.refresh ();
        f dir)
    in
    Console.Status_line.remove_overlay overlay;
    res
  ;;
end

let is_vendored dir =
  find_dir dir
  >>| function
  | None -> false
  | Some d -> Dir.status d = Vendored
;;

let ancestor_vcs =
  Memo.lazy_ ~name:"ancestor_vcs" (fun () ->
    if Execution_env.inside_dune
    then Memo.return None
    else (
      let rec loop dir =
        if Fpath.is_root dir
        then None
        else (
          let dir = Filename.dirname dir in
          match Readdir.read_directory dir with
          | Ok files ->
            let files = Filename.Array.Set.of_list files in
            (match Vcs.Kind.of_dir_contents ~files ~dirs:Filename.Array.Map.empty with
             | Some kind -> Some { Vcs.kind; root = Path.of_string dir }
             | None -> loop dir)
          | Error unix_error ->
            User_warning.emit
              [ Pp.textf
                  "Unable to read directory %s. Will not look for VCS root in parent \
                   directories."
                  dir
              ; Unix_error.Detailed.pp_reason unix_error
              ];
            None)
      in
      Memo.return (loop (Path.to_absolute_filename Path.root))))
;;

let nearest_vcs dir =
  let* dir = nearest_dir dir in
  match dir.vcs with
  | This vcs -> Memo.return (Some vcs)
  | Ancestor_vcs -> Memo.Lazy.force ancestor_vcs
;;
