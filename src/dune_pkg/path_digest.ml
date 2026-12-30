open Import

let unix_error path error =
  User_error.raise
    [ Pp.textf "Can't digest path %S:" (Path.to_string path)
    ; Unix_error.Detailed.pp error
    ]
;;

let ok_exn path = function
  | Ok x -> x
  | Error error -> unix_error path error
;;

let digest path =
  let module M = Dune_digest.Manual in
  let h = M.create () in
  (* The directories reached through symlinks so far. Each one is only visited
     once, so that a cycle of symlinks is not followed forever. *)
  let followed = ref String.Set.empty in
  let rec loop path =
    match Path.stat path with
    | Error (ENOENT, _, _) -> M.string h "missing"
    | Error error -> unix_error path error
    | Ok ({ Unix.st_kind = S_REG; _ } as stats) ->
      M.string h "file";
      M.bool h (Dune_digest.Stats_for_digest.of_unix_stats stats).executable;
      M.digest h (Unix_error.Detailed.catch Dune_digest.file path |> ok_exn path)
    | Ok { st_kind = S_DIR; _ } ->
      (match (Path.lstat path |> ok_exn path).st_kind with
       | S_LNK ->
         let target =
           Unix_error.Detailed.catch
             (fun path -> Unix.realpath (Path.to_string path))
             path
           |> ok_exn path
         in
         if String.Set.mem !followed target
         then (
           M.string h "followed";
           M.string h target)
         else (
           followed := String.Set.add !followed target;
           directory path)
       | _ -> directory path)
    | Ok { st_kind; _ } ->
      User_error.raise
        [ Pp.textf
            "Can't digest path %S: Unexpected file kind %S (%s)"
            (Path.to_string path)
            (File_kind.to_string st_kind)
            (File_kind.to_string_hum st_kind)
        ]
  and directory path =
    let entries =
      Path.readdir_unsorted path |> ok_exn path |> List.sort ~compare:Filename.compare
    in
    M.string h "directory";
    M.int h (List.length entries);
    List.iter entries ~f:(fun name ->
      M.string h (Filename.to_string name);
      loop (Path.relative_fname path name))
  in
  (match Path.stat path with
   | Ok _ -> ()
   | Error error -> unix_error path error);
  loop path;
  M.get h
;;
