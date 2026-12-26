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
  let indexed = List.mapi resolved_packages ~f:(fun i w -> i, w) |> Int.Map.of_list_exn in
  let from_dirs, from_git =
    let _dune, without_dune =
      Int.Map.partition_map indexed ~f:(function
        | Dune -> Left ()
        | Rest t -> Right t)
    in
    let dirs, git =
      Int.Map.partition_map without_dune ~f:(fun (resolved_package : rest) ->
        match resolved_package.extra_files with
        | Git_files (files_dir, rev) -> Right (files_dir, rev)
        | Inside_files_dir dir -> Left dir)
    in
    dirs, git
  in
  let+ from_git =
    if Int.Map.is_empty from_git
    then Fiber.return []
    else (
      let files_with_idx =
        Int.Map.to_list_concat_map from_git ~f:(fun idx (files_dir, rev) ->
          match files_dir with
          | None -> []
          | Some files_dir ->
            Rev_store.At_rev.directory_entries rev ~recursive:true files_dir
            |> Rev_store.File.Set.to_list_map ~f:(fun file -> idx, files_dir, file))
      in
      let* rev_store = Rev_store.get in
      List.map files_with_idx ~f:(fun (_, _, file) -> file)
      |> Rev_store.content_of_files rev_store
      >>| List.map2 files_with_idx ~f:(fun (idx, files_dir, file) content ->
        let entry =
          let local_file =
            Rev_store.File.path file
            |> Path.Local.descendant ~of_:files_dir
            |> Option.value_exn
          in
          { File_entry.local_file; original = Content content }
        in
        idx, entry))
  in
  let open Result.O in
  let+ from_dirs =
    Int.Map.to_list from_dirs
    |> Result.List.concat_map ~f:(fun (idx, files_dir) ->
      match files_dir with
      | None -> Ok []
      | Some files_dir ->
        let+ local_files = scan_files_entries files_dir in
        List.map local_files ~f:(fun local_file ->
          ( idx
          , { File_entry.original = Path (Path.append_local files_dir local_file)
            ; local_file
            } )))
  in
  List.rev_append from_git from_dirs
  |> Int.Map.of_list_multi
  |> Int.Map.merge indexed ~f:(fun _ pkg files ->
    match pkg with
    | None -> assert false
    | Some _ -> Some (Option.value files ~default:[]))
  |> Int.Map.values
;;

let digest_extra_files : extra_files -> Dune_digest.t = function
  | Inside_files_dir path_opt ->
    (match path_opt with
     | None ->
       Sexp.List [ Atom "inside_files_dir"; Atom "none" ]
       |> Sexp.to_string
       |> Dune_digest.string
     | Some path -> Path_digest.digest_with_lstat path)
  | Git_files (path_opt, rev) ->
    let path_str =
      match path_opt with
      | None -> "None"
      | Some p -> sprintf "Some %s" (Path.Local.to_string p)
    in
    Sexp.List
      [ Atom "git_files"
      ; Atom path_str
      ; Atom (Rev_store.At_rev.rev rev |> Rev_store.Object.to_hex)
      ]
    |> Sexp.to_string
    |> Dune_digest.string
;;

let digest_opam_file (opam : OpamFile.OPAM.t) =
  let module M = Dune_digest.Manual in
  let h = M.create () in
  let url h (u : OpamUrl.t) = M.string h (OpamUrl.to_string u) in
  let hash h (x : OpamHash.t) = M.string h (OpamHash.to_string x) in
  let basename h b = M.string h (OpamFilename.Base.to_string b) in
  let filter h f = M.string h (OpamFilter.to_string f) in
  let filtered_formula h f = M.string h (OpamFilter.string_of_filtered_formula f) in
  let env_update h (var, op, value, comment) =
    M.string h var;
    M.string h (OpamPrinter.FullPos.env_update_op_kind op);
    M.string h value;
    M.option h ~f:M.string comment
  in
  let command h (args, flt) =
    M.list h args ~f:(fun h (arg, arg_flt) ->
      (match arg with
       | OpamTypes.CString s ->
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
    M.option h (OpamFile.URL.subpath u) ~f:(fun h sp ->
      M.string h (OpamFilename.SubPath.normalised_string sp))
  in
  M.string h (OpamVersion.to_string opam.opam_version);
  M.option h opam.name ~f:(fun h n -> M.string h (OpamPackage.Name.to_string n));
  M.option h opam.version ~f:(fun h v -> M.string h (OpamPackage.Version.to_string v));
  filtered_formula h opam.depends;
  filtered_formula h opam.depopts;
  filtered_formula h opam.conflicts;
  M.list h opam.conflict_class ~f:(fun h n -> M.string h (OpamPackage.Name.to_string n));
  filter h opam.available;
  M.list h opam.flags ~f:(fun h fl -> M.string h (OpamTypesBase.string_of_pkg_flag fl));
  M.list h ~f:env_update opam.env;
  M.list h ~f:command opam.build;
  M.list h ~f:command opam.run_test;
  M.list h ~f:command opam.install;
  M.list h ~f:command opam.remove;
  M.list h ~f:basename opam.substs;
  M.list h opam.patches ~f:(fun h (b, flt) ->
    basename h b;
    M.option h ~f:filter flt);
  M.list h ~f:env_update opam.build_env;
  M.list h opam.features ~f:(fun h (var, ff, doc) ->
    M.string h (OpamVariable.to_string var);
    filtered_formula h ff;
    M.string h doc);
  M.list h opam.extra_sources ~f:(fun h (b, u) ->
    basename h b;
    file_url h u);
  let msg_list h xs =
    M.list h xs ~f:(fun h (s, flt) ->
      M.string h s;
      M.option h ~f:filter flt)
  in
  msg_list h opam.messages;
  msg_list h opam.post_messages;
  M.list h opam.depexts ~f:(fun h (pkgs, flt) ->
    M.list h (OpamSysPkg.Set.elements pkgs) ~f:(fun h p ->
      M.string h (OpamSysPkg.to_string p));
    filter h flt);
  msg_list h opam.libraries;
  msg_list h opam.syntax;
  M.option h ~f:url opam.dev_repo;
  M.list h opam.pin_depends ~f:(fun h (pkg, u) ->
    M.string h (OpamPackage.to_string pkg);
    url h u);
  M.list h ~f:M.string opam.maintainer;
  M.list h ~f:M.string opam.author;
  M.list h ~f:M.string opam.license;
  M.list h ~f:M.string opam.tags;
  M.list h ~f:M.string opam.homepage;
  M.list h ~f:M.string opam.doc;
  M.list h ~f:M.string opam.bug_reports;
  M.list h (String.Map.to_list opam.extensions) ~f:(fun h (k, v) ->
    M.string h k;
    M.string h (OpamPrinter.FullPos.value v));
  M.option h ~f:file_url opam.url;
  M.option h opam.descr ~f:(fun h d -> M.string h (OpamFile.Descr.full d));
  M.option h opam.extra_files ~f:(fun h xs ->
    M.list h xs ~f:(fun h (b, x) ->
      basename h b;
      hash h x));
  M.option h ~f:M.string opam.locked;
  M.list h ~f:command opam.deprecated_build_test;
  M.list h ~f:command opam.deprecated_build_doc;
  M.get h |> Dune_digest.to_string
;;

let digest res_pkg =
  (* We are explicitly ignoring [loc] here because we don't need to take into
     account the location of the opam file. *)
  Sexp.record
    [ "opam_file", Atom (digest_opam_file (opam_file res_pkg))
    ; ( "package"
      , let opam_pkg = package res_pkg in
        Sexp.record
          [ "name", Atom (OpamPackage.name opam_pkg |> OpamPackage.Name.to_string)
          ; "version", Atom (OpamPackage.version opam_pkg |> OpamPackage.Version.to_string)
          ] )
    ; "dune_build", Atom (dune_build res_pkg |> Bool.to_string)
    ; ( "extra_files"
      , Atom
          ((match extra_files res_pkg with
            | None -> ""
            | Some files -> digest_extra_files files |> Dune_digest.to_string)
           |> Dune_digest.string
           |> Dune_digest.to_string) )
    ]
  |> Sexp.to_string
  |> Dune_digest.string
;;
