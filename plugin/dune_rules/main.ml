open Stdune
module Scheduler = Dune_scheduler.Scheduler
module Path = Dune_rules_plugin.Path
module Query = Dune_rules_plugin.Query
module Sexp = Dune_rules_plugin.Sexp

module Plugin =
  Dune_rules_plugin.Make (Rpc.Private.Fiber) (Rpc.Csexp_rpc.Session) (Rpc.Client)

module Request = Plugin.Request

let s = Sexp.atom_or_quoted_string
let form name args = Sexp.List (Sexp.atom name :: args)
let error ~loc fmt = Printf.ksprintf (Dune_rules_plugin.error ~loc) fmt

let dir_files req =
  let open Query.O in
  let+ dir_contents = Query.read_dir (Request.dir req) in
  match dir_contents with
  | None -> []
  | Some { Query.Dir_contents.files; sub_dirs = _ } ->
    List.map files ~f:Path.Filename.to_string
;;

let bash_n_fields =
  Sexp.parse_many
    {|
(alias runtest)
(action (run %{bin:bash} -n %{deps}))
|}
;;

let shellcheck_fields =
  Sexp.parse_many
    {|
(alias runtest)
(enabled_if %{bin-available:shellcheck})
(action (run %{bin:shellcheck} -s bash %{deps}))
|}
;;

let check_sh req =
  let open Fiber.O in
  let+ files = Request.query req (dir_files req) in
  let scripts =
    List.filter_map files ~f:(fun file ->
      if String.ends_with ~suffix:".sh" file then Some (s file) else None)
  in
  match scripts with
  | [] ->
    error
      ~loc:(Request.loc req)
      "No .sh scripts found in %s"
      (Path.to_string (Request.dir req))
  | _ :: _ ->
    let bash_rules =
      List.map scripts ~f:(fun script ->
        form "rule" (form "deps" [ script ] :: bash_n_fields))
    in
    bash_rules @ [ form "rule" (form "deps" scripts :: shellcheck_fields) ]
;;

let rec is_non_runtime_dep = function
  | Sexp.Atom (A (":with-test" | ":with-doc" | ":with-dev-setup")) -> true
  | Sexp.List xs -> List.exists xs ~f:is_non_runtime_dep
  | Sexp.Atom _ | Sexp.Quoted_string _ | Sexp.Template _ -> false
;;

let parse_dep = function
  | Sexp.Atom (A name) | Sexp.Quoted_string name -> Some name
  | Sexp.List ((Sexp.Atom (A name) | Sexp.Quoted_string name) :: rest) ->
    if List.exists rest ~f:is_non_runtime_dep then None else Some name
  | _ -> None
;;

let parse_dune_project contents =
  Sexp.parse_many contents
  |> List.filter_map ~f:(function
    | Sexp.List (Sexp.Atom (A "package") :: fields) ->
      List.find_map fields ~f:(function
        | Sexp.List [ Sexp.Atom (A "name"); (Sexp.Atom (A pkg) | Sexp.Quoted_string pkg) ]
          -> Some pkg
        | _ -> None)
      |> Option.map ~f:(fun name ->
        let deps =
          List.find_map fields ~f:(function
            | Sexp.List (Sexp.Atom (A "depends") :: deps) ->
              Some (List.filter_map deps ~f:parse_dep)
            | _ -> None)
          |> Option.value ~default:[]
        in
        name, deps)
    | _ -> None)
  |> String.Map.of_list_reduce ~f:( @ )
;;

let read_dune_project req =
  let dune_project = Path.relative_exn (Request.project_root req) "dune-project" in
  let open Query.O in
  let+ contents = Query.file_contents dune_project in
  match contents with
  | None -> error ~loc:(Request.loc req) "Missing %s" (Path.to_string dune_project)
  | Some contents -> parse_dune_project contents
;;

let opam_templates req ~from =
  let open Fiber.O in
  let+ packages, files =
    Request.query
      req
      (let open Query.O in
       let+ packages = read_dune_project req
       and+ files = dir_files req in
       packages, files)
  in
  let existing_files = String.Set.of_list files in
  let from = s from in
  String.Map.to_list_filter_map packages ~f:(fun pkg _deps ->
    let target = pkg ^ ".opam.template" in
    if String.Set.mem existing_files target
    then None
    else Some (form "rule" [ form "copy" [ from; s target ] ]))
;;

let github_workflows entries =
  List.concat_map entries ~f:(fun (target, input, extra_args) ->
    let input_s = s input in
    let gen_s = s (target ^ ".gen") in
    let run =
      form
        "run"
        (s "../../ci/update_version.exe" :: (List.map extra_args ~f:s @ [ input_s ]))
    in
    [ form
        "rule"
        [ form "deps" [ input_s ]
        ; form "target" [ gen_s ]
        ; form "action" [ form "with-stdout-to" [ Sexp.var "target"; run ] ]
        ]
    ; form
        "rule"
        [ form "alias" [ s "runtest" ]
        ; form "action" [ form "diff" [ s target; gen_s ] ]
        ]
    ])
;;

let empty_mli modules =
  List.map modules ~f:(fun m ->
    form "rule" [ form "write-file" [ s (m ^ ".mli"); Sexp.quoted "" ] ])
;;

let transitive_packages workspace_deps pkgs =
  let rec visit acc pkg =
    if String.Set.mem acc pkg
    then acc
    else (
      match String.Map.find workspace_deps pkg with
      | None -> acc
      | Some deps ->
        let acc = String.Set.add acc pkg in
        List.fold_left deps ~init:acc ~f:visit)
  in
  List.fold_left pkgs ~init:String.Set.empty ~f:visit
;;

let cram_packages req ~applies_to ~packages =
  let open Fiber.O in
  let+ workspace_deps = Request.query req (read_dune_project req) in
  let packages =
    List.map packages ~f:(fun (loc, pkg) ->
      if not (String.Map.mem workspace_deps pkg)
      then error ~loc "Unknown workspace package %S in cram-packages" pkg;
      pkg)
  in
  let pkg_deps =
    transitive_packages workspace_deps packages
    |> String.Set.to_list_map ~f:(fun pkg -> form "package" [ s pkg ])
  in
  let deps = form "deps" pkg_deps in
  let fields =
    match applies_to with
    | None -> [ deps ]
    | Some items -> [ form "applies_to" (List.map items ~f:s); deps ]
  in
  [ form "cram" fields ]
;;

let cram_windows_fields =
  Sexp.parse_many
    {|
(enabled_if (= %{os_type} Win32))
(alias runtest-windows)
|}
;;

let cram_windows tests =
  [ form "cram" (form "applies_to" (List.map tests ~f:s) :: cram_windows_fields) ]
;;

let compile_c_cmd = Sexp.parse_many "%{cc} -c -fPIC -o %{target} %{c}"
let archive_c_cmd = Sexp.parse_many "ar rcs %{target} %{deps}"
let shared_c_prefix = Sexp.parse_many "%{cc} -shared -o %{target}"

let cram_c_library req ~name =
  let open Fiber.O in
  let+ files, system =
    Request.query
      req
      (let open Query.O in
       let+ files = dir_files req
       and+ system = Query.ocaml_config "system" in
       files, system)
  in
  let unique_file suffix =
    match List.filter files ~f:(String.ends_with ~suffix) with
    | [ file ] -> file
    | [] ->
      error
        ~loc:(Request.loc req)
        "No *%s file found in %s"
        suffix
        (Path.to_string (Request.dir req))
    | _ :: _ :: _ ->
      error
        ~loc:(Request.loc req)
        "Multiple *%s files found in %s"
        suffix
        (Path.to_string (Request.dir req))
  in
  let source = unique_file ".c" in
  let header = unique_file ".h" in
  let obj = Stdlib.Filename.remove_extension source ^ ".o" in
  let obj_s = s obj in
  let lib_a = sprintf "lib%s.a" name in
  let lib_so = sprintf "lib%s.so" name in
  let rule ~deps ~target action =
    form
      "rule"
      [ form "deps" deps
      ; form "target" [ s target ]
      ; form "action" [ form "run" action ]
      ]
  in
  (* On macOS, a shared library linked without -install_name records its output
     path (e.g. "./libexample.so") as its install name; use @rpath so dlopen
     consults consumers' rpath instead of failing to load. *)
  let rpath =
    if Option.equal String.equal system (Some "macosx")
    then [ s (sprintf "-Wl,-install_name,@rpath/%s" lib_so) ]
    else []
  in
  [ rule ~deps:[ form ":c" [ s source ]; s header ] ~target:obj compile_c_cmd
  ; rule ~deps:[ obj_s ] ~target:lib_a archive_c_cmd
  ; rule ~deps:[ obj_s ] ~target:lib_so (shared_c_prefix @ rpath @ [ Sexp.var "deps" ])
  ]
;;

let bench_mains req ~exclude =
  let open Fiber.O in
  let+ dir_contents = Request.query req (Query.read_dir (Request.dir req)) in
  let exclude = String.Set.of_list exclude in
  let libs =
    match dir_contents with
    | None -> String.Set.empty
    | Some { Query.Dir_contents.files; sub_dirs } ->
      let from_files =
        List.filter_map files ~f:(fun file ->
          match String.drop_suffix (Path.Filename.to_string file) ~suffix:"_bench.ml" with
          | Some "" | None -> None
          | Some prefix -> Some (prefix ^ "_bench"))
      in
      let from_dirs =
        List.filter_map sub_dirs ~f:(fun dir ->
          let name = Path.Filename.to_string dir in
          if String.ends_with ~suffix:"_bench" name && String.length name > 6
          then Some name
          else None)
      in
      String.Set.diff (String.Set.of_list (from_files @ from_dirs)) exclude
  in
  if String.Set.is_empty libs
  then
    error
      ~loc:(Request.loc req)
      "No *_bench benchmarks found in %s"
      (Path.to_string (Request.dir req))
  else
    String.Set.to_list libs
    |> List.concat_map ~f:(fun lib ->
      let name = lib ^ "_main" in
      let contents = sprintf "Inline_benchmarks_public.Runner.main ~libname:%S\n" lib in
      [ form "rule" [ form "write-file" [ s (name ^ ".ml"); Sexp.quoted contents ] ]
      ; form
          "executable"
          [ form "name" [ s name ]
          ; form "allow_overlapping_dependencies" []
          ; form "modules" [ s name ]
          ; form "libraries" [ s lib; s "core_bench.inline_benchmarks" ]
          ]
      ])
;;

module Command = struct
  type t =
    | Check_sh
    | Opam_templates of string
    | Github_workflows of (string * string * string list) list
    | Empty_mli of string list
    | Cram_packages of
        { applies_to : string list option
        ; packages : (Dune_rules_plugin.Loc.t * string) list
        }
    | Cram_windows of string list
    | Cram_c_library of string
    | Bench_mains of { exclude : string list }
end

let decode_command =
  let open Sexp.Decoder in
  let repeat1_list p = repeat1 p >>| Nonempty_list.to_list in
  let strings = repeat1_list string in
  let* cmd =
    enum
      [ "check-sh", return Command.Check_sh
      ; ( "opam-templates"
        , let+ from = string in
          Command.Opam_templates from )
      ; ( "github-workflows"
        , let+ entries =
            repeat1_list
              (enter
                 (let+ target = string
                  and+ input = string
                  and+ extra_args = repeat string in
                  target, input, extra_args))
          in
          Command.Github_workflows entries )
      ; ( "empty-mli"
        , let+ modules = strings in
          Command.Empty_mli modules )
      ; ( "cram-packages"
        , fields
            (let+ applies_to = field_o "applies_to" strings
             and+ packages = field "packages" (repeat1_list (located string)) in
             Command.Cram_packages { applies_to; packages }) )
      ; ( "cram-windows"
        , let+ tests = strings in
          Command.Cram_windows tests )
      ; ( "cram-c-library"
        , let+ name = string in
          Command.Cram_c_library name )
      ; ( "bench-mains"
        , fields
            (let+ exclude = field ~default:[] "exclude" strings in
             Command.Bench_mains { exclude }) )
      ]
  in
  cmd
;;

let rules req =
  match Request.decode decode_command req with
  | Command.Check_sh -> check_sh req
  | Opam_templates from -> opam_templates req ~from
  | Github_workflows entries -> Fiber.return (github_workflows entries)
  | Empty_mli modules -> Fiber.return (empty_mli modules)
  | Cram_packages { applies_to; packages } -> cram_packages req ~applies_to ~packages
  | Cram_windows tests -> Fiber.return (cram_windows tests)
  | Cram_c_library name -> cram_c_library req ~name
  | Bench_mains { exclude } -> bench_mains req ~exclude
;;

let () =
  let where =
    match Dune_rpc.Private.Where.of_env Env.initial with
    | Ok where -> where
    | Error `Missing -> invalid_arg "this program must be started by Dune"
    | Error (`Exn exn) -> raise exn
  in
  let config =
    { Scheduler.Config.concurrency = 1
    ; print_ctrl_c_warning = false
    ; watch_exclusions = []
    }
  in
  try
    Scheduler.Run.go config (fun () ->
      let open Fiber.O in
      let* conn =
        Rpc.Csexp_rpc.Client.create (Rpc.Where.to_socket where)
        |> Rpc.Csexp_rpc.Client.connect_exn
      in
      Plugin.run conn ~f:rules)
  with
  | Dune_scheduler.Shutdown.E (Signal _) -> exit 130
  | Dune_scheduler.Shutdown.E _ | Dune_util.Report_error.Already_reported -> exit 1
;;
