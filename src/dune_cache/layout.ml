open Import

let ( / ) = Path.relative
let build_cache_dir = lazy (Lazy.force Dune_util.cache_root_dir / "db")
let legacy_cache_dir = Dune_util.cache_root_dir
let temp_dir = lazy (Lazy.force build_cache_dir / "temp")

let cache_path ~dir ~hex =
  let shard = String.sub hex ~pos:0 ~len:2 |> Filename.of_string_unchecked in
  let hex = Filename.of_string_unchecked hex in
  Path.relative_fname (Path.relative_fname dir shard) hex
;;

let list_entries ~storage =
  let readdir where = Path.readdir_unsorted where |> Result.value ~default:[] in
  let entries dir =
    match
      let dir_s = Filename.to_string dir in
      String.length dir_s = 2 && String.for_all ~f:Char.is_lowercase_hex dir_s
    with
    | false -> []
    | true ->
      let dir = Path.relative_fname storage dir in
      readdir dir
      |> List.filter_map ~f:(fun entry_name ->
        if Filename.to_string entry_name |> Digest.from_hex |> Option.is_some
        then Some (Path.relative_fname dir entry_name)
        else None)
  in
  readdir storage |> List.to_seq |> Seq.concat_map ~f:(fun x -> List.to_seq (entries x))
;;

module type Versioned = sig
  val metadata_storage_dir : Version.Metadata.t -> Path.t Lazy.t
  val file_storage_dir : Version.File.t -> Path.t Lazy.t
  val file_path : Version.File.t -> file_digest:Digest.t -> Path.t
  val list_metadata_entries : Version.Metadata.t -> Path.t Seq.t
  val list_file_entries : Version.File.t -> Path.t Seq.t
end

module Make_versioned (Root : sig
    val root : Path.t Lazy.t
  end) : Versioned = struct
  let metadata_storage_dir t =
    lazy (Lazy.force Root.root / "meta" / Version.Metadata.to_string t)
  ;;

  let file_storage_dir =
    let directory version =
      lazy (Lazy.force Root.root / "files" / Version.File.to_string version)
    in
    let v3 = directory Version.File.V3 in
    let v4 = directory Version.File.V4 in
    function
    | Version.File.V3 -> v3
    | V4 -> v4
  ;;

  let file_path t ~file_digest =
    let dir = Lazy.force (file_storage_dir t) in
    cache_path ~dir ~hex:(Digest.to_string file_digest)
  ;;

  let list_metadata_entries t =
    list_entries ~storage:(Lazy.force (metadata_storage_dir t))
  ;;

  let list_file_entries t = list_entries ~storage:(Lazy.force (file_storage_dir t))
end

module Legacy = Make_versioned (struct
    let root = legacy_cache_dir
  end)

module Versioned = Make_versioned (struct
    let root = build_cache_dir
  end)

let metadata_storage_dir = Versioned.metadata_storage_dir Version.Metadata.current

let metadata_path ~rule_or_action_digest =
  cache_path
    ~dir:(Lazy.force metadata_storage_dir)
    ~hex:(Digest.to_string rule_or_action_digest)
;;

let file_storage_dir = Versioned.file_storage_dir Version.File.current
let file_path = Versioned.file_path Version.File.current

let create_cache_directories () =
  [ Lazy.force temp_dir; Lazy.force metadata_storage_dir; Lazy.force file_storage_dir ]
  |> Result.List.iter ~f:(fun path ->
    match Fpath.mkdir_p_strict (Path.to_string path) with
    | `Already_exists | `Created -> Ok ()
    | `Not_a_dir -> Error (path, Unix.ENOTDIR)
    | exception Unix.Unix_error (e, _, _) -> Error (path, e))
;;
