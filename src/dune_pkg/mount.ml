open Import
open Fiber.O

type backend =
  | Path of Path.t
  | Git of Rev_store.At_rev.t

let equal_backend a b =
  match a, b with
  | Path a, Path b -> Path.equal a b
  | Git a, Git b -> Rev_store.At_rev.equal a b
  | _, _ -> false
;;

let backend_repr =
  Repr.variant
    "mount-backend"
    [ Repr.case "Path" Path.repr ~proj:(function
        | Path path -> Some path
        | Git _ -> None)
    ; Repr.case "Git" (Repr.abstract Dyn.opaque) ~proj:(function
        | Git repo -> Some repo
        | Path _ -> None)
    ]
;;

let backend_to_dyn = Repr.to_dyn backend_repr

type t = backend

let backend t = t

let of_opam_url loc url =
  let* () = Fiber.return () in
  match Opam_url.classify url loc with
  | `Path dir -> Fiber.return (Path dir)
  | `Git ->
    let+ rev =
      let* rev_store = Rev_store.get in
      Opam_url.resolve_and_fetch_revision url ~loc rev_store >>| User_error.ok_exn
    in
    Git rev
  | `Archive ->
    (* To prevent cache dir from growing too much, `/tmp/` stores the archive
       when running `dune pkg lock`. We download and extract the archive
       everytime the command runs.
       CR-someday maiste: downloading and extracting should be cached to be
       reused by the `dune build` command. *)
    let dir = Temp.(create Dir ~prefix:"dune" ~suffix:"fetch-pinning") in
    Source.fetch_archive_cached (loc, url)
    >>= (function
     | Error message_opt ->
       raise (User_error.E (Source.archive_fetch_error url message_opt))
     | Ok archive ->
       let target =
         let file_digest = Digest.file (Path.to_string archive) |> Digest.to_hex in
         Path.relative dir file_digest
       in
       let archive_driver =
         Archive_driver.choose_for_filename_default_to_tar (Opam_url.base_url url)
       in
       let+ () =
         Archive_driver.extract archive_driver ~archive ~target ~strip_top_level:true
       in
       Path target)
;;

let read t file =
  match t with
  | Git rev -> Rev_store.At_rev.content rev file
  | Path dir ->
    let+ () = Fiber.return () in
    let file = Path.append_local dir file in
    (match Io.read_file ~binary:true file with
     | Ok s -> Some s
     | Error `Not_found -> None
     | Error `Is_a_dir ->
       Code_error.raise "mount file is a directory" [ "file", Path.to_dyn file ]
     | Error (`Other exn) -> raise exn)
;;

let stat t path =
  let+ () = Fiber.return () in
  match t with
  | Path dir ->
    let path = Path.append_local dir path in
    (match (Unix.stat (Path.to_string path)).st_kind with
     | S_REG -> `File
     | S_DIR -> `Dir
     | _ -> `Absent_or_unrecognized
     | exception Unix.Unix_error (ENOENT, _, _) -> `Absent_or_unrecognized)
  | Git rev ->
    (match
       Rev_store.File.Set.is_empty
         (Rev_store.At_rev.directory_entries rev ~recursive:false path)
     with
     | false -> `Dir
     | true ->
       (match Path.Local.parent path with
        | None -> `Absent_or_unrecognized
        | Some parent ->
          let files = Rev_store.At_rev.directory_entries ~recursive:false rev parent in
          let basename = Path.Local.basename path in
          if
            Rev_store.File.Set.exists files ~f:(fun file ->
              let path = Rev_store.File.path file in
              Filename.equal basename (Path.Local.basename path))
          then `File
          else `Absent_or_unrecognized))
;;

let readdir t dir =
  let+ () = Fiber.return () in
  match t with
  | Git rev ->
    Rev_store.At_rev.directory_entries ~recursive:false rev dir
    |> Rev_store.File.Set.to_list_map ~f:(fun file ->
      Rev_store.File.path file |> Path.Local.basename)
    |> Filename.Map.of_list_map_exn ~f:(fun fname -> fname, `File)
  | Path p ->
    let dir = Path.append_local p dir in
    (match Path.readdir_unsorted_with_kinds dir with
     | Error e -> Unix_error.Detailed.raise e
     | Ok listing ->
       List.filter_map listing ~f:(fun (name, kind) ->
         match
           match kind with
           | S_REG -> Some `File
           | S_DIR -> Some `Dir
           | S_LNK ->
             (match
                (Unix.stat (Path.to_string (Path.relative_fname dir name))).st_kind
              with
              | S_REG -> Some `File
              | S_DIR -> Some `Dir
              | _ -> None)
           | _ -> None
         with
         | None -> None
         | Some kind -> Some (name, kind))
       |> Filename.Map.of_list_exn)
;;
