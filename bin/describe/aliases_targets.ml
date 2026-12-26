open Import

let ls_term (fetch_results : Load_rules.Loaded.build -> string list) =
  let+ builder = Common.Builder.term
  (* CR-someday Alizter: document this option *)
  and+ paths = Arg.(value & pos_all string [ "." ] & info [] ~docv:"DIR" ~doc:None)
  and+ context =
    Common.context_arg
      ~doc:(Some "The context to look in. Defaults to the default context.")
  in
  let common, config = Common.init builder in
  Scheduler_setup.go_with_rpc_server ~common ~config
  @@ fun () ->
  Build_system.run_exn
  @@ fun () ->
  let open Memo.O in
  let* (_ : Dune_rules.Main.build_system) = Util.setup () in
  let header = List.length paths > 1 in
  let+ paragraphs =
    Memo.parallel_map paths ~f:(fun path ->
      (* The user supplied directory *)
      let dir = Path.of_string path |> Path.Expert.try_localize_external in
      (* The _build and source tree version of this directory *)
      let build_dir, src_dir =
        match (dir : Path.t) with
        | In_source_tree d ->
          Path.Build.append_source (Dune_engine.Context_name.build_dir context) d, d
        | In_build_dir d ->
          let src_dir =
            (* We only drop the build context if it is correct. *)
            match Path.Build.extract_build_context d with
            | Some (dir_context_name, d) ->
              if
                Dune_engine.Context_name.equal
                  context
                  (Dune_engine.Context_name.of_string
                     (Filename.to_string dir_context_name))
              then d
              else
                User_error.raise
                  [ Pp.textf
                      "Directory %s is not in context %S."
                      (Path.to_string_maybe_quoted dir)
                      (Dune_engine.Context_name.to_string context)
                  ]
            | None -> Code_error.raise "aliases_targets: build dir without context" []
          in
          d, src_dir
        | External _ ->
          User_error.raise
            [ Pp.textf
                "Directories outside of the project are not supported: %s"
                (Path.to_string_maybe_quoted dir)
            ]
      in
      (* First check if it's a directory target *)
      let+ build =
        Load_rules.load_build_dir ~dir:build_dir
        >>= function
        | Under_directory_target _ ->
          User_error.raise
            [ Pp.textf
                "Directory %s is a directory target. This command does not support the \
                 inspection of directory targets."
                (Path.to_string dir)
            ]
        | Build build ->
          (* Check if directory exists in source tree or is a valid build-only directory *)
          let+ () =
            Source_tree.find_dir src_dir
            >>= function
            | Some _ -> Memo.return () (* Exists in source tree *)
            | None ->
              (* Not in source tree, check if it's a valid build-only subdirectory *)
              (match Path.Build.parent build_dir with
               | None ->
                 (* Build context root always exists *)
                 Memo.return ()
               | Some parent_dir ->
                 Load_rules.load_build_dir ~dir:parent_dir
                 >>| (function
                  | Build { allowed_subdirs; _ } ->
                    let subdir_set =
                      Dune_engine.Dir_set.descend
                        allowed_subdirs
                        (Path.Build.basename build_dir)
                    in
                    if Dune_engine.Dir_set.here subdir_set
                    then ()
                    else
                      User_error.raise
                        [ Pp.textf "Directory %s does not exist." (Path.to_string dir) ]
                  | Under_directory_target _ ->
                    User_error.raise
                      [ Pp.textf "Directory %s does not exist." (Path.to_string dir) ]))
          in
          build
      in
      let targets = fetch_results build in
      (* If we are printing multiple directories, we print the directory
         name as a header. *)
      (if header then [ Pp.textf "%s:" (Path.to_string dir) ] else [])
      @ [ Pp.concat_map targets ~f:Pp.text ~sep:Pp.space ]
      |> Pp.concat ~sep:Pp.space)
  in
  Console.print
    [ Pp.vbox @@ Pp.concat_map ~f:Pp.vbox paragraphs ~sep:(Pp.seq Pp.space Pp.space) ]
;;

module Aliases_cmd = struct
  let fetch_results (build : Load_rules.Loaded.build) =
    Dune_engine.Alias.Name.Map.to_list_map build.aliases ~f:(fun name _ ->
      Dune_engine.Alias.Name.to_string name)
  ;;

  let term = ls_term fetch_results

  let command =
    let doc = "Print aliases in a given directory. Works similarly to ls." in
    Cmd.v (Cmd.info "aliases" ~doc ~envs:Common.envs) term
  ;;
end

module Targets_cmd = struct
  let fetch_results ({ rules_here; _ } : Load_rules.Loaded.build) =
    let file_targets =
      Filename.Map.to_list_map rules_here.by_file_targets ~f:(fun fn _ ->
        Filename.to_string fn)
    in
    let dir_targets =
      Filename.Map.to_list_map rules_here.by_directory_targets ~f:(fun fn _ ->
        Filename.to_string fn ^ Filename.dir_sep)
    in
    List.sort ~compare:String.compare (file_targets @ dir_targets)
  ;;

  let term = ls_term fetch_results

  let command =
    let doc = "Print targets in a given directory. Works similarly to ls." in
    Cmd.v (Cmd.info "targets" ~doc ~envs:Common.envs) term
  ;;
end
