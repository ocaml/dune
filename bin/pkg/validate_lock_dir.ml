open Import
module Package_universe = Dune_pkg.Package_universe

let info =
  let doc = "Validate that a lockdir contains a solution for local packages" in
  let man = [ `S "DESCRIPTION"; `P doc ] in
  Cmd.info "validate-lockdir" ~doc ~man
;;

let validate_lock_dirs ~lock_dirs () =
  let open Fiber.O in
  let* workspace = Memo.run (Workspace.workspace ()) in
  Pkg_common.error_if_pkg_management_disabled workspace;
  let* lock_dirs_by_path, local_packages =
    (let open Memo.O in
     let* local_packages = Pkg_common.find_local_packages in
     let+ lock_dirs_by_path =
       Pkg_common.Lock_dirs_arg.read_lock_dirs
         lock_dirs
         ~local_packages:(Package_name.Set.of_keys local_packages)
     in
     lock_dirs_by_path, local_packages)
    |> Memo.run
  in
  if List.is_empty lock_dirs_by_path
  then
    let+ () = Fiber.return () in
    Console.print [ Pp.text "No lockdirs to validate." ]
  else
    let+ universes =
      Fiber.parallel_map lock_dirs_by_path ~f:(function
        | p, Error e -> Fiber.return (Some (Path.source p, `Parse_error e))
        | lock_dir_path, Ok lock_dir ->
          let lock_dir_path = Path.source lock_dir_path in
          let+ platform = Pkg_common.solver_env_from_system_and_context ~lock_dir_path in
          (match Package_universe.create ~platform local_packages lock_dir with
           | Ok _ -> None
           | Error e -> Some (lock_dir_path, `Lock_dir_out_of_sync e)))
      >>| List.filter_opt
    in
    match universes with
    | [] -> ()
    | errors_by_path ->
      List.iter errors_by_path ~f:(fun (path, error) ->
        match error with
        | `Parse_error error ->
          User_message.prerr
            (User_message.make
               [ Pp.textf "Failed to parse lockdir %s:" (Path.to_string_maybe_quoted path)
               ; User_message.pp error
               ])
        | `Lock_dir_out_of_sync error ->
          User_message.prerr
            (User_message.make
               [ Pp.textf
                   "Lockdir %s does not contain a solution for local packages:"
                   (Path.to_string path)
               ]);
          User_message.prerr error);
      User_error.raise
        [ Pp.text "Some lockdirs do not contain solutions for local packages:"
        ; Pp.enumerate errors_by_path ~f:(fun (path, _) -> Pp.text (Path.to_string path))
        ]
;;

let term =
  let+ config, lock_dirs = Pkg_common.Lock_dirs_arg.term in
  Scheduler_setup.no_build_no_rpc ~config (validate_lock_dirs ~lock_dirs)
;;

let command = Cmd.v info term
