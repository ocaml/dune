open Import
open Dune_rules

module Target = struct
  type t =
    | File of Path.Build.t
    | Alias of Alias_name.t
end

module Test_description = struct
  type t =
    { name : string
    ; source_dir : Path.Source.t
    ; package : Package.Name.t option
    ; enabled : bool
    ; loc : Loc.t
    ; target : Target.t
    }

  let to_dyn { name; source_dir; package; enabled; loc; target } =
    let open Dyn in
    let source_dir = Path.Source.to_string source_dir in
    let target =
      match target with
      | Target.File path -> Path.Build.to_string path
      | Alias alias -> "@" ^ source_dir ^ "/" ^ Alias_name.to_string alias
    in
    record
      [ "name", string name
      ; "source_dir", string source_dir
      ; "package", option (fun p -> string (Package.Name.to_string p)) package
      ; "enabled", bool enabled
      ; "location", string (Loc.to_file_colon_line loc)
      ; "target", string target
      ]
  ;;
end

module Crawl = struct
  open Memo.O

  module Cram_dir_tests = Monoid.Appendable_list (struct
      type t = Source_tree.Dir.t * (Source.Cram_test.t, Cram_rules.error) result list
    end)

  module Cram_dir_tests_map_reduce =
    Source_tree.Make_map_reduce_with_progress (Cram_dir_tests)

  let collect_cram_tests () =
    (* Directory cram tests are data-only; traversing them would report their
       run.t files as nested file cram tests. *)
    let traverse =
      { Source_dir_status.Map.data_only = false; vendored = true; normal = true }
    in
    let+ dirs =
      Cram_dir_tests_map_reduce.map_reduce
        ~traverse
        ~trace_event_name:"Describe cram tests"
        ~f:(fun dir ->
          let+ tests = Cram_rules.cram_tests dir in
          if List.is_empty tests
          then Appendable_list.empty
          else Appendable_list.singleton (dir, tests))
    in
    Appendable_list.to_list_rev dirs
  ;;

  let describe_stanza ~sctx ~dir ~source_dir stanza =
    let eval_enabled_if enabled_if =
      let* expander = Super_context.expander sctx ~dir in
      Expander.eval_blang expander enabled_if
    in
    let describe ~enabled ~package ~loc targets =
      let package = Option.map package ~f:Dune_lang.Package.name in
      List.map targets ~f:(fun (name, target) ->
        { Test_description.name; source_dir; package; enabled; loc; target })
    in
    match Stanza.repr stanza with
    | Tests.T (tests : Tests.t) ->
      let+ enabled = eval_enabled_if tests.enabled_if in
      (* the private names of the tests, each replaced by its public name when
         there is one *)
      let names =
        let private_names = Nonempty_list.to_list_map tests.exes.names ~f:snd in
        match tests.exes.public_names with
        | None -> private_names
        | Some public_names ->
          List.map2
            private_names
            (Nonempty_list.to_list_map public_names ~f:snd)
            ~f:(fun name public_name -> Option.value public_name ~default:name)
      in
      let targets =
        List.map names ~f:(fun name ->
          name, Target.File (Path.Build.relative dir (name ^ ".exe")))
      in
      describe ~enabled ~package:tests.package ~loc:tests.exes.buildable.loc targets
    | Library.T lib ->
      (match Sub_system_name.Map.find lib.sub_systems Inline_tests_info.Tests.name with
       | Some (Dune_rules.Inline_tests_info.Tests.T inline_tests) ->
         let+ enabled = eval_enabled_if inline_tests.enabled_if in
         let name = Lib_name.Local.to_string (snd lib.name) in
         let alias = Alias_name.of_string ("runtest-" ^ name) in
         describe
           ~enabled
           ~package:(Library.package lib)
           ~loc:lib.buildable.loc
           [ name, Target.Alias alias ]
       | _ -> Memo.return [])
    | _ -> Memo.return []
  ;;

  let describe_cram_dir (context : Context.t) (source_dir, tests)
    : Test_description.t list Memo.t
    =
    let source_dir_path = Source_tree.Dir.path source_dir in
    let dir = Path.Build.append_source (Context.build_dir context) source_dir_path in
    let dune_version = Source_tree.Dir.project source_dir |> Dune_project.dune_version in
    let+ descriptions = Cram_rules.describe_tests ~dir ~dune_version ~tests in
    List.concat_map
      descriptions
      ~f:(fun { Cram_rules.Description.alias; packages; enabled; loc } ->
        let packages =
          match Package.Name.Set.to_list packages with
          | [] -> [ None ]
          | packages -> List.map packages ~f:Option.some
        in
        let name = Alias_name.to_string alias in
        let target = Target.Alias alias in
        List.map packages ~f:(fun package ->
          { Test_description.name
          ; source_dir = source_dir_path
          ; package
          ; enabled
          ; loc
          ; target
          }))
  ;;

  (* Main entry: crawl and describe all test stanzas *)
  let tests sctx : Test_description.t list Memo.t =
    let context = Super_context.context sctx in
    let* dune_files =
      Dune_file.dune_files ~root:(Context_name.build_dir (Context.name context))
    and* cram_tests = collect_cram_tests () in
    let+ stanza_descriptions =
      Memo.parallel_map dune_files ~f:(fun (dune_file : Dune_file.t) ->
        let* stanzas = Dune_file.stanzas dune_file in
        let dir = Dune_file.output_dir dune_file in
        let source_dir = Path.Source.of_local (Dune_file.dir dune_file) in
        Memo.parallel_map stanzas ~f:(describe_stanza ~sctx ~dir ~source_dir)
        >>| List.concat)
    and+ cram_descriptions =
      Memo.parallel_map cram_tests ~f:(describe_cram_dir context)
    in
    List.concat (stanza_descriptions @ cram_descriptions)
  ;;
end

let term : unit Term.t =
  let+ builder = Common.Builder.term
  and+ context_name = Common.context_arg ~doc:(Some "Build context to use.")
  and+ format = Describe_format.arg in
  Build.describe builder ~context_name (fun _root super_context ->
    let open Memo.O in
    let* tests_data = Crawl.tests super_context in
    let dyn_data =
      List.map tests_data ~f:Test_description.to_dyn |> fun list -> Dyn.List list
    in
    Describe_format.print_dyn format dyn_data;
    Memo.return ())
;;

let command =
  let doc =
    "Print out the tests defined in the project. The output format of this command is \
     experimental and is subject to change without warning"
  in
  let info = Cmd.info ~doc "tests" in
  Cmd.v info term
;;
