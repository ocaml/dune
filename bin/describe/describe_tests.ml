open Import
open Dune_rules

module Test_description = struct
  type t =
    { name : string
    ; source_dir : string
    ; package : string option
    ; enabled : bool
    ; location : string
    ; target : string
    }

  let to_dyn { name; source_dir; package; enabled; location; target } =
    let open Dyn in
    record
      [ "name", string name
      ; "source_dir", string source_dir
      ; "package", option string package
      ; "enabled", bool enabled
      ; "location", string location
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
    Source_tree.Make_map_reduce_with_progress (Memo) (Cram_dir_tests)

  (* Collect all non-cram test stanzas. *)
  let collect_test_stanzas ~sctx (context : Context.t)
    : (Stanza.t * Path.Build.t * Expander.t) list Memo.t
    =
    let context_name = Context.name context in
    let* dune_files = Dune_load.dune_files context_name in
    Memo.parallel_map dune_files ~f:(fun (dune_file : Dune_file.t) ->
      Dune_file.stanzas dune_file
      >>= fun stanzas ->
      let dir =
        Path.Build.append_source (Context.build_dir context) (Dune_file.dir dune_file)
      in
      let* expander = Super_context.expander sctx ~dir in
      Memo.return
        (List.filter_map stanzas ~f:(fun stanza ->
           match Stanza.repr stanza with
           | Tests.T _ -> Some (stanza, dir, expander)
           | Library.T lib ->
             (match
                Sub_system_name.Map.find lib.sub_systems Inline_tests_info.Tests.name
              with
              | Some (Dune_rules.Inline_tests_info.Tests.T _) ->
                Some (stanza, dir, expander)
              | _ -> None)
           | _ -> None)))
    >>| List.concat
  ;;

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

  (* Transform a non-cram test stanza into a list of Test_description.t. *)
  let describe_stanza stanza dir expander : Test_description.t list Memo.t =
    match Stanza.repr stanza with
    | Tests.T (tests : Tests.t) ->
      let* enabled = Expander.eval_blang expander tests.enabled_if in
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
      let package =
        Option.map tests.package ~f:(fun p ->
          Dune_lang.Package.name p |> Dune_lang.Package_name.to_string)
      in
      let location = Loc.to_file_colon_line tests.exes.buildable.loc in
      let source_dir = Path.Build.drop_build_context_exn dir |> Path.Source.to_string in
      let descs =
        List.map names ~f:(fun name ->
          let target = Path.Build.relative dir (name ^ ".exe") |> Path.Build.to_string in
          { Test_description.name; source_dir; package; enabled; location; target })
      in
      Memo.return descs
    | Library.T lib ->
      let* enabled =
        let inline_tests =
          match Sub_system_name.Map.find lib.sub_systems Inline_tests_info.Tests.name with
          | Some (Dune_rules.Inline_tests_info.Tests.T t) -> t
          | _ -> assert false
        in
        Expander.eval_blang expander inline_tests.enabled_if
      in
      let name = Lib_name.Local.to_string (snd lib.name) in
      let package =
        Option.map (Library.package lib) ~f:(fun p ->
          Dune_lang.Package.name p |> Dune_lang.Package_name.to_string)
      in
      let location = Loc.to_file_colon_line lib.buildable.loc in
      let source_dir = Path.Build.drop_build_context_exn dir |> Path.Source.to_string in
      let target =
        "@" ^ source_dir ^ "/runtest-" ^ Lib_name.Local.to_string (snd lib.name)
      in
      let description =
        { Test_description.name; source_dir; package; enabled; location; target }
      in
      Memo.return [ description ]
    | _ -> Code_error.raise "Describe_tests.describe_stanza: unexpected stanza" []
  ;;

  let describe_cram_dir (context : Context.t) (source_dir, tests)
    : Test_description.t list Memo.t
    =
    let source_dir_path = Source_tree.Dir.path source_dir in
    let source_dir_string = Path.Source.to_string source_dir_path in
    let dir = Path.Build.append_source (Context.build_dir context) source_dir_path in
    let dune_version = Source_tree.Dir.project source_dir |> Dune_project.dune_version in
    let+ descriptions = Cram_rules.describe_tests ~dir ~dune_version ~tests in
    List.map descriptions ~f:(fun (description : Cram_rules.Description.t) ->
      let package = Option.map description.package ~f:Dune_lang.Package_name.to_string in
      let target = "@" ^ source_dir_string ^ "/" ^ description.name in
      { Test_description.name = description.name
      ; source_dir = source_dir_string
      ; package
      ; enabled = description.enabled
      ; location = description.location
      ; target
      })
  ;;

  (* Main entry: crawl and describe all test stanzas *)
  let tests build_system context : Test_description.t list Memo.t =
    let sctx =
      let { Dune_rules.Main.contexts = _; scontexts } = build_system in
      Context_name.Map.find_exn scontexts (Context.name context)
    in
    let* stanzas = collect_test_stanzas ~sctx context
    and* cram_tests = collect_cram_tests () in
    let* stanza_descriptions =
      Memo.parallel_map stanzas ~f:(fun (stanza, dir, expander) ->
        describe_stanza stanza dir expander)
    and* cram_descriptions =
      Memo.parallel_map cram_tests ~f:(describe_cram_dir context)
    in
    List.concat (stanza_descriptions @ cram_descriptions) |> Memo.return
  ;;
end

let term : unit Term.t =
  let+ builder = Common.Builder.term
  and+ context_name = Common.context_arg ~doc:(Some "Build context to use.")
  and+ format = Describe_format.arg in
  Build.describe builder ~context_name (fun _common setup super_context ->
    let open Memo.O in
    let context = Super_context.context super_context in
    let* tests_data = Crawl.tests setup context in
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
