open Import
open Memo.O

module File = struct
  module T = struct
    type t =
      { ino : int
      ; dev : int
      }

    let repr =
      Repr.record
        "dir-contents-file"
        [ Repr.field "ino" Repr.int ~get:(fun t -> t.ino)
        ; Repr.field "dev" Repr.int ~get:(fun t -> t.dev)
        ]
    ;;

    let to_dyn = Repr.to_dyn repr

    include Repr.Poly (struct
        type nonrec t = t

        let repr = repr
      end)
  end

  include T

  let dummy = { ino = 0; dev = 0 }
  let of_stats (st : Fs_memo.Reduced_stats.t) = { ino = st.st_ino; dev = st.st_dev }

  module Map = Map.Make (T)

  let of_source_path p = Fs_memo.path_stat (In_source_dir p) >>| Result.map ~f:of_stats
end

type t =
  { files : Filename.Array.Set.t
  ; dirs : File.t Filename.Array.Map.t
  }

let files t = t.files
let dirs t = t.dirs

let equal x y =
  Filename.Array.Set.equal x.files y.files
  && Filename.Array.Map.equal x.dirs y.dirs ~equal:(fun f1 f2 -> File.compare f1 f2 = Eq)
;;

let empty = { files = Filename.Array.Set.empty; dirs = Filename.Array.Map.empty }

let to_dyn { files; dirs } =
  let open Dyn in
  record
    [ "files", Set (Filename.Array.Set.to_list_map files ~f:Filename.to_dyn)
    ; ( "dirs"
      , list
          (pair string File.to_dyn)
          (Filename.Array.Map.to_list_map dirs ~f:(fun name file ->
             Filename.to_string name, file)) )
    ]
;;

(* Returns [true] for special files such as character devices of sockets; see
   #3124 for more on issues caused by special devices *)
let is_special (st_kind : Unix.file_kind) =
  match st_kind with
  | S_CHR | S_BLK | S_FIFO | S_SOCK -> true
  | _ -> false
;;

let is_temp_name fn = Dune_scheduler.File_watcher.is_temp_name (Filename.to_string fn)

(* Editors only use the other temporary names, such as [4913] and [#foo#], for
   files. *)
let is_temp_dir_name fn =
  let fn = Filename.to_string fn in
  String.starts_with ~prefix:".#" fn
  || String.ends_with ~suffix:".swp" fn
  || String.ends_with ~suffix:"~" fn
;;

let of_source_path_impl path =
  Fs_memo.dir_contents (In_source_dir path)
  >>= function
  | Error unix_error ->
    User_warning.emit
      [ Pp.textf
          "Unable to read directory %s. Ignoring."
          (Path.Source.to_string_maybe_quoted path)
      ; Pp.text "Remove this message by ignoring by adding:"
      ; Pp.textf "(dirs \\ %s)" (Path.Source.basename path |> Filename.to_string)
      ; Pp.textf
          "to the dune file: %s"
          (Path.Source.to_string_maybe_quoted
             (Path.Source.relative (Path.Source.parent_exn path) "dune"))
      ; Unix_error.Detailed.pp_reason unix_error
      ];
    Memo.return (Error unix_error)
  | Ok dir_contents ->
    let files, dirs_to_scan =
      Fs_memo.Dir_contents.to_list dir_contents
      |> List.filter_partition_map ~f:(fun (fn, (kind : File_kind.t)) ->
        let path = Path.Source.relative_fname path fn in
        if is_special kind || Path.Source.is_in_build_dir path || is_temp_dir_name fn
        then List.Skip
        else (
          match kind with
          | S_DIR -> List.Right (`Directory (fn, path))
          | S_LNK -> List.Right (`Symlink (fn, path))
          | _ when is_temp_name fn -> List.Skip
          | _ -> List.Left fn))
    in
    let+ symlink_files, dirs =
      Memo.parallel_map dirs_to_scan ~f:(function
        | `Directory (fn, path) ->
          let+ file =
            File.of_source_path path
            >>| function
            | Ok file -> file
            | Error _ -> File.dummy
          in
          List.Right (fn, file)
        | `Symlink (fn, path) ->
          Fs_memo.path_stat (In_source_dir path)
          >>| (function
           | Ok ({ st_kind = S_DIR; _ } as st) -> List.Right (fn, File.of_stats st)
           | (Ok _ | Error _) when is_temp_name fn -> List.Skip
           | Ok _ | Error _ -> List.Left fn))
      >>| List.filter_partition_map ~f:Fun.id
    in
    let files = Filename.Array.Set.of_sorted_list files in
    let files =
      match symlink_files with
      | [] -> files
      | symlink_files ->
        Filename.Array.Set.union files (Filename.Array.Set.of_sorted_list symlink_files)
    in
    let dirs = Filename.Array.Map.of_list_exn dirs in
    { files; dirs } |> Result.ok
;;

(* Having a cutoff here speeds up incremental rebuilds quite a bit when a
   directory contents is invalidated but the result stays the same. *)
let of_source_path_memo =
  Memo.create
    "readdir-of-source-path"
    ~input:(module Path.Source)
    ~initial_store_size:1024
    ~cutoff:(Result.equal equal Unix_error.Detailed.equal)
    of_source_path_impl
;;

let of_source_path = Memo.exec of_source_path_memo
