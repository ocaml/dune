open Import

let term =
  let+ builder = Common.Builder.term
  and+ format = Describe_format.arg
  and+ _ = Describe_lang_compat.arg
  and+ filenames_only =
    let doc =
      "Print opam filenames, each on their own line. This ignores the --format argument."
    in
    Arg.(value & flag & info [ "files" ] ~doc:(Some doc))
  in
  let common, config = Common.init builder in
  Scheduler_setup.go_with_rpc_server ~common ~config
  @@ fun () ->
  Build_system.run_exn
  @@ fun () ->
  let open Memo.O in
  let+ project = Source_tree.root () >>| Source_tree.Dir.project in
  let packages =
    Dune_project.including_hidden_packages project
    |> Dune_rules.Only_packages.Clflags.filter_packages ~vendored:false
    |> Package.Name.Map.values
  in
  let opam_file_to_dyn pkg =
    let opam_file = Package.opam_file pkg |> Path.Source.of_local |> Path.source in
    let contents =
      if Dune_project.generate_opam_files project
      then (
        let template_file = Dune_rules.Opam_create.template_file opam_file in
        let template =
          if Fpath.exists (Path.to_string template_file)
          then Some (template_file, Io.read_file_exn template_file)
          else None
        in
        Dune_rules.Opam_create.generate project pkg ~template)
      else Io.read_file_exn opam_file
    in
    Dyn.Tuple [ String (Path.to_string opam_file); String contents ]
  in
  if filenames_only
  then
    Console.print
      [ Pp.vbox
          (Pp.concat_map ~sep:Pp.cut packages ~f:(fun pkg ->
             Package.opam_file pkg |> Path.Source.of_local |> Path.source |> Path.pp))
      ]
  else packages |> Dyn.list opam_file_to_dyn |> Describe_format.print_dyn format
;;

let command =
  let doc = "Print information about the opam files that have been discovered." in
  let info = Cmd.info ~doc "opam-files" in
  Cmd.v info term
;;
