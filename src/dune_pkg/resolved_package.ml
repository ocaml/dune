open Import

type extra_files =
  | Inside_files_dir of Path.t option
  | Git_files of Path.Local.t option * Rev_store.At_rev.t

type rest =
  { opam_file : OpamFile.OPAM.t
  ; package : OpamPackage.t
  ; extra_files : extra_files
  ; loc : Loc.t
  ; dune_build : bool
  }

type nonrec t =
  | Dune
  | Rest of rest

let dune = Dune

let dune_build = function
  | Dune -> false
  | Rest t -> t.dune_build
;;

let loc = function
  | Dune -> Loc.none
  | Rest t -> t.loc
;;

let package = function
  | Dune -> Dune_dep.package
  | Rest t -> t.package
;;

let opam_file = function
  | Dune -> Dune_dep.opam_file
  | Rest t -> t.opam_file
;;

let with_opam_file opam_file = function
  | Dune ->
    Code_error.raise
      "Attempted to set an opam file on a Dune build. This is unsupported."
      []
  | Rest r -> Rest { r with opam_file }
;;

let extra_files = function
  | Dune -> None
  | Rest t -> Some t.extra_files
;;

let git_repo package (loc, opam_file) rev ~files_dir ~url =
  let opam_file = Opam_file.opam_file_with ~package ~url opam_file in
  Rest
    { dune_build = false
    ; loc
    ; package
    ; opam_file
    ; extra_files = Git_files (files_dir, rev)
    }
;;

let local_fs package (loc, opam_file) ~dir ~files_dir ~url =
  let files_dir = Option.map files_dir ~f:(Path.append_local dir) in
  let opam_file = Opam_file.opam_file_with ~package ~url opam_file in
  Rest
    { dune_build = false
    ; loc
    ; package
    ; extra_files = Inside_files_dir files_dir
    ; opam_file
    }
;;

(* Scan a path recursively down retrieving a list of all files together with their
   relative path. *)
let scan_files_entries path =
  match Path.stat path with
  | Error (Unix.ENOENT, _, _) -> Ok []
  | Error e -> Unix_error.Detailed.raise e
  | _ ->
    (try
       Ok
         (Fpath.traverse_files
            ~dir:(Path.to_string path)
            ~init:[]
            ~f:(fun ~dir filename acc ->
              let local_path =
                Path.Local.relative_fname (Path.Local.of_string dir) filename
              in
              local_path :: acc))
     with
     | Unix.Unix_error (err, a, e) ->
       Error
         (User_error.make
            ~loc:(Loc.in_file path)
            [ Pp.text "Unable to read file in opam repository:"
            ; Unix_error.Detailed.pp (err, a, e)
            ]))
;;

let local_package ~command_source (loc, opam_file) opam_package =
  let dune_build =
    match (command_source : Local_package.command_source) with
    | Assume_defaults -> true
    | Opam_file _ -> false
  in
  let opam_file = Opam_file.opam_file_with ~package:opam_package ~url:None opam_file in
  let package = OpamFile.OPAM.package opam_file in
  Rest { dune_build; opam_file; package; loc; extra_files = Inside_files_dir None }
;;

open Fiber.O

let get_opam_package_files resolved_packages =
  let results = Array.make (List.length resolved_packages) [] in
  let git_files = ref [] in
  let dir_entries = ref [] in
  List.iteri resolved_packages ~f:(fun idx -> function
    | Dune -> ()
    | Rest { extra_files = Git_files (Some files_dir, rev); _ } ->
      Rev_store.At_rev.directory_entries rev ~recursive:true files_dir
      |> Rev_store.File.Set.iter ~f:(fun file ->
        git_files := (idx, files_dir, file) :: !git_files)
    | Rest { extra_files = Inside_files_dir (Some files_dir); _ } ->
      dir_entries := (idx, files_dir) :: !dir_entries
    | Rest { extra_files = Git_files (None, _) | Inside_files_dir None; _ } -> ());
  let+ () =
    match !git_files with
    | [] -> Fiber.return ()
    | files_with_idx ->
      let* rev_store = Rev_store.get in
      List.map files_with_idx ~f:(fun (_, _, file) -> file)
      |> Rev_store.content_of_files rev_store
      >>| List.iter2 files_with_idx ~f:(fun (idx, files_dir, file) content ->
        let local_file =
          Rev_store.File.path file
          |> Path.Local.descendant ~of_:files_dir
          |> Option.value_exn
        in
        let entry = { File_entry.local_file; original = Content content } in
        results.(idx) <- entry :: results.(idx))
  in
  let open Result.O in
  let+ () =
    Result.List.iter (List.rev !dir_entries) ~f:(fun (idx, files_dir) ->
      let+ local_files = scan_files_entries files_dir in
      results.(idx)
      <- List.rev_map local_files ~f:(fun local_file ->
           { File_entry.original = Path (Path.append_local files_dir local_file)
           ; local_file
           }))
  in
  Array.to_list results
;;

let digest_extra_files = function
  | Inside_files_dir None -> `None
  | Inside_files_dir (Some path) ->
    (match Path.lstat path with
     | Error (Unix.ENOENT, _, _) -> `None
     | _ -> `Dir (Path_digest.digest_with_lstat path))
  | Git_files (path_opt, rev) -> `Git (path_opt, rev)
;;

let feed_opam_file h (opam : OpamFile.OPAM.t) =
  let module M = Dune_digest.Manual in
  let url h (u : OpamUrl.t) = M.string h (OpamUrl.to_string u) in
  let hash h (x : Checksum.t) = M.string h (Checksum.to_string x) in
  let basename h b = M.string h (Path.Local.to_string b) in
  let filter h f = M.string h (OpamFilter.to_string f) in
  let filtered_formula h f = M.string h (OpamFilter.string_of_filtered_formula f) in
  let env_update h (var, op, value) =
    M.string h var;
    M.string h (OpamPrinter.env_update_op op);
    M.string h value
  in
  let command h (args, flt) =
    M.list h args ~f:(fun h (arg, arg_flt) ->
      (match arg with
       | OpamFile.CString s ->
         M.int h 0;
         M.string h s
       | CIdent s ->
         M.int h 1;
         M.string h s);
      M.option h ~f:filter arg_flt);
    M.option h ~f:filter flt
  in
  let file_url h u =
    url h (OpamFile.URL.url u);
    M.list h ~f:url (OpamFile.URL.mirrors u);
    M.list h ~f:hash (OpamFile.URL.checksum u);
    M.option h (OpamFile.URL.subpath u) ~f:M.string
  in
  M.string h opam.opam_version;
  M.option h opam.name ~f:(fun h n -> M.string h (Package_name.to_string n));
  M.option h opam.version ~f:(fun h v -> M.string h (OpamPackage.Version.to_string v));
  filtered_formula h opam.depends;
  filtered_formula h opam.depopts;
  filtered_formula h opam.conflicts;
  M.list h opam.conflict_class ~f:(fun h n -> M.string h (Package_name.to_string n));
  filter h opam.available;
  M.list h opam.flags ~f:(fun h fl -> M.string h (OpamFile.string_of_pkg_flag fl));
  M.list h ~f:env_update opam.env;
  M.list h ~f:command opam.build;
  M.list h ~f:command opam.install;
  M.list h ~f:basename opam.substs;
  M.list h opam.patches ~f:(fun h (b, flt) ->
    basename h b;
    M.option h ~f:filter flt);
  M.list h ~f:env_update opam.build_env;
  M.list h opam.extra_sources ~f:(fun h (b, u) ->
    basename h b;
    file_url h u);
  M.list h opam.depexts ~f:(fun h (pkgs, flt) ->
    M.list h (OpamFile.Sys_pkg.Set.elements pkgs) ~f:(fun h p ->
      M.string h (OpamFile.Sys_pkg.to_string p));
    filter h flt);
  M.list h opam.pin_depends ~f:(fun h (pkg, u) ->
    M.string h (OpamPackage.to_string pkg);
    url h u);
  M.option h ~f:file_url opam.url;
  M.option h ~f:M.string opam.synopsis
;;

let digest res_pkg =
  (* We are explicitly ignoring [loc] here because we don't need to take into
     account the location of the opam file. *)
  let extra_files = Option.map (extra_files res_pkg) ~f:digest_extra_files in
  let module M = Dune_digest.Manual in
  let h = M.create () in
  feed_opam_file h (opam_file res_pkg);
  let opam_pkg = package res_pkg in
  M.string h (OpamPackage.name opam_pkg |> Package_name.to_string);
  M.string h (OpamPackage.version opam_pkg |> OpamPackage.Version.to_string);
  M.bool h (dune_build res_pkg);
  M.option h extra_files ~f:(fun h -> function
    | `None -> M.int h 0
    | `Dir d ->
      M.int h 1;
      M.string h (Dune_digest.to_string_raw d)
    | `Git (path_opt, rev) ->
      M.int h 2;
      M.option h path_opt ~f:(fun h p -> M.string h (Path.Local.to_string p));
      M.string h (Rev_store.At_rev.rev rev |> Rev_store.Object.to_hex));
  M.get h
;;
