open Stdune
module Scheduler = Dune_scheduler.Scheduler
module Path = Dune_rules_plugin.Path
module Query = Dune_rules_plugin.Query
module Sexp = Dune_rules_plugin.Sexp

module Plugin =
  Dune_rules_plugin.Make (Rpc.Private.Fiber) (Rpc.Csexp_rpc.Session) (Rpc.Client)

module Request = Plugin.Request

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
  let+ dir_contents = Request.query req (Query.read_dir (Request.dir req)) in
  let scripts =
    match dir_contents with
    | None -> []
    | Some { Query.Dir_contents.files; sub_dirs = _ } ->
      List.filter_map files ~f:(fun file ->
        if Path.Filename.check_suffix file ".sh"
        then Some (Path.Filename.to_string file)
        else None)
  in
  match scripts with
  | [] ->
    Dune_rules_plugin.error
      ~loc:(Request.loc req)
      (Printf.sprintf "No .sh scripts found in %s" (Path.to_string (Request.dir req)))
  | _ :: _ ->
    let open Sexp in
    let bash_rules =
      List.map scripts ~f:(fun script ->
        list (atom "rule" :: list [ atom "deps"; atom script ] :: bash_n_fields))
    in
    let shellcheck_rule =
      list
        (atom "rule"
         :: list (atom "deps" :: List.map scripts ~f:atom)
         :: shellcheck_fields)
    in
    bash_rules @ [ shellcheck_rule ]
;;

let opam_templates ~from ~packages =
  let open Sexp in
  List.map packages ~f:(fun pkg ->
    list [ atom "rule"; list [ atom "copy"; atom from; atom (pkg ^ ".opam.template") ] ])
;;

let github_workflows entries =
  let open Sexp in
  List.concat_map entries ~f:(fun (target, input, extra_args) ->
    let gen = target ^ ".gen" in
    let cmd =
      atom "run"
      :: atom "../../ci/update_version.exe"
      :: (List.map extra_args ~f:atom @ [ atom input ])
    in
    [ list
        [ atom "rule"
        ; list [ atom "deps"; atom input ]
        ; list [ atom "target"; atom gen ]
        ; list [ atom "action"; list [ atom "with-stdout-to"; var "target"; list cmd ] ]
        ]
    ; list
        [ atom "rule"
        ; list [ atom "alias"; atom "runtest" ]
        ; list [ atom "action"; list [ atom "diff"; atom target; atom gen ] ]
        ]
    ])
;;

let empty_mli modules =
  let open Sexp in
  List.map modules ~f:(fun m ->
    list
      [ atom "rule"
      ; list [ atom "with-stdout-to"; atom (m ^ ".mli"); list [ atom "echo"; quoted "" ] ]
      ])
;;

let workspace_package_deps =
  [ "stdune", [ "dyn"; "ordering"; "top-closure"; "fs-io" ]
  ; "dyn", [ "ordering" ]
  ; "ocamlc-loc", [ "dyn" ]
  ; "dune-rpc", [ "stdune"; "ocamlc-loc"; "xdg" ]
  ; "dune-rpc-lwt", [ "dune-rpc" ]
  ; "dune-monitor", [ "dune-rpc"; "dune-rpc-lwt"; "stdune"; "xdg" ]
  ; "dune-rules-plugin", [ "dune-rpc" ]
  ; "dune-rules-plugin-lwt", [ "dune-rules-plugin"; "dune-rpc-lwt" ]
  ; "dune-site", [ "dune-private-libs" ]
  ]
;;

let transitive_packages pkgs =
  let rec visit acc pkg =
    if String.Set.mem acc pkg
    then acc
    else (
      let acc = String.Set.add acc pkg in
      match List.assoc workspace_package_deps pkg with
      | None -> acc
      | Some deps -> List.fold_left deps ~init:acc ~f:visit)
  in
  List.fold_left pkgs ~init:String.Set.empty ~f:visit |> String.Set.to_list
;;

let cram_packages ~applies_to ~extra_deps ~packages =
  let open Sexp in
  let pkg_deps =
    transitive_packages packages
    |> List.map ~f:(fun pkg -> list [ atom "package"; atom pkg ])
  in
  let fields =
    (match applies_to with
     | None -> []
     | Some items -> [ list (atom "applies_to" :: items) ])
    @ [ list (atom "deps" :: (extra_deps @ pkg_deps)) ]
  in
  [ list (atom "cram" :: fields) ]
;;

let cram_windows_fields =
  Sexp.parse_many
    {|
(enabled_if (= %{os_type} Win32))
(alias runtest-windows)
|}
;;

let cram_windows tests =
  let open Sexp in
  [ list
      (atom "cram"
       :: list (atom "applies_to" :: List.map tests ~f:atom)
       :: cram_windows_fields)
  ]
;;

let cram_c_library ~name ~source ~header ~macos_rpath =
  let open Sexp in
  let obj = Stdlib.Filename.remove_extension source ^ ".o" in
  let lib_a = Printf.sprintf "lib%s.a" name in
  let lib_so = Printf.sprintf "lib%s.so" name in
  let rule ~deps ~target ~extra_fields action =
    list
      ((atom "rule"
        :: list (atom "deps" :: deps)
        :: list [ atom "target"; atom target ]
        :: extra_fields)
       @ [ list [ atom "action"; list (atom "run" :: action) ] ])
  in
  let compile =
    rule
      ~deps:[ list [ atom ":c"; atom source ]; atom header ]
      ~target:obj
      ~extra_fields:[]
      [ var "cc"; atom "-c"; atom "-fPIC"; atom "-o"; var "target"; var "c" ]
  in
  let archive =
    rule
      ~deps:[ atom obj ]
      ~target:lib_a
      ~extra_fields:[]
      [ atom "ar"; atom "rcs"; var "target"; var "deps" ]
  in
  let shared =
    let shared_action extra_args =
      [ var "cc"; atom "-shared"; atom "-o"; var "target" ] @ extra_args @ [ var "deps" ]
    in
    if macos_rpath
    then
      [ rule
          ~deps:[ atom obj ]
          ~target:lib_so
          ~extra_fields:
            [ list [ atom "enabled_if"; list [ atom "="; var "system"; atom "macosx" ] ] ]
          (shared_action [ atom (Printf.sprintf "-Wl,-install_name,@rpath/%s" lib_so) ])
      ; rule
          ~deps:[ atom obj ]
          ~target:lib_so
          ~extra_fields:
            [ list [ atom "enabled_if"; list [ atom "<>"; var "system"; atom "macosx" ] ]
            ]
          (shared_action [])
      ]
    else [ rule ~deps:[ atom obj ] ~target:lib_so ~extra_fields:[] (shared_action []) ]
  in
  compile :: archive :: shared
;;

let bench_mains libs =
  let open Sexp in
  List.map libs ~f:(fun lib ->
    let name = lib ^ "_main" in
    list
      [ atom "executable"
      ; list [ atom "name"; atom name ]
      ; list [ atom "allow_overlapping_dependencies" ]
      ; list [ atom "modules"; atom name ]
      ; list [ atom "libraries"; atom lib; atom "core_bench.inline_benchmarks" ]
      ])
;;

let decode_raw_list =
  let open Sexp.Decoder in
  repeat1 raw >>| Nonempty_list.to_list >>| List.map ~f:Sexp.Ast.remove_locs
;;

module Command = struct
  type t =
    | Check_sh
    | Opam_templates of
        { from : string
        ; packages : string list
        }
    | Github_workflows of (string * string * string list) list
    | Empty_mli of string list
    | Cram_packages of
        { applies_to : Sexp.t list option
        ; extra_deps : Sexp.t list
        ; packages : string list
        }
    | Cram_windows of string list
    | Cram_c_library of
        { name : string
        ; source : string
        ; header : string
        ; macos_rpath : bool
        }
    | Bench_mains of string list
end

let decode_command =
  let open Sexp.Decoder in
  let* cmd =
    enum
      [ "check-sh", return Command.Check_sh
      ; ( "opam-templates"
        , fields
            (let+ from = field "from" string
             and+ packages = field "packages" (repeat1 string) in
             Command.Opam_templates { from; packages = Nonempty_list.to_list packages }) )
      ; ( "github-workflows"
        , let+ entries =
            repeat1
              (enter
                 (let+ target = string
                  and+ input = string
                  and+ extra_args = repeat string in
                  target, input, extra_args))
          in
          Command.Github_workflows (Nonempty_list.to_list entries) )
      ; ( "empty-mli"
        , let+ modules = repeat1 string in
          Command.Empty_mli (Nonempty_list.to_list modules) )
      ; ( "cram-packages"
        , fields
            (let+ applies_to = field_o "applies_to" decode_raw_list
             and+ extra_deps = field ~default:[] "deps" decode_raw_list
             and+ packages = field "packages" (repeat1 string) in
             Command.Cram_packages
               { applies_to; extra_deps; packages = Nonempty_list.to_list packages }) )
      ; ( "cram-windows"
        , let+ tests = repeat1 string in
          Command.Cram_windows (Nonempty_list.to_list tests) )
      ; ( "cram-c-library"
        , fields
            (let+ name = field "name" string
             and+ source = field "source" string
             and+ header = field "header" string
             and+ macos_rpath = field_b "macos_rpath" in
             Command.Cram_c_library { name; source; header; macos_rpath }) )
      ; ( "bench-mains"
        , let+ libs = repeat1 string in
          Command.Bench_mains (Nonempty_list.to_list libs) )
      ]
  in
  cmd
;;

let rules req =
  match Request.decode decode_command req with
  | Command.Check_sh -> check_sh req
  | Opam_templates { from; packages } -> Fiber.return (opam_templates ~from ~packages)
  | Github_workflows entries -> Fiber.return (github_workflows entries)
  | Empty_mli modules -> Fiber.return (empty_mli modules)
  | Cram_packages { applies_to; extra_deps; packages } ->
    Fiber.return (cram_packages ~applies_to ~extra_deps ~packages)
  | Cram_windows tests -> Fiber.return (cram_windows tests)
  | Cram_c_library { name; source; header; macos_rpath } ->
    Fiber.return (cram_c_library ~name ~source ~header ~macos_rpath)
  | Bench_mains libs -> Fiber.return (bench_mains libs)
;;

let () =
  let where =
    match Rpc.Where.Where.get ~env:Sys.getenv_opt ~build_dir:"_build" with
    | Ok (Some where) -> where
    | Ok None -> invalid_arg "this program must be started by Dune"
    | Error exn -> raise exn
  in
  let config : Scheduler.Config.t =
    { concurrency = 1; print_ctrl_c_warning = false; watch_exclusions = [] }
  in
  try
    Scheduler.Run.go config ~file_watcher:No_watcher (fun () ->
      let open Fiber.O in
      let* conn =
        Rpc.Csexp_rpc.Client.create (Rpc.Where.to_socket where)
        |> Rpc.Csexp_rpc.Client.connect_exn
      in
      Plugin.run conn ~f:rules)
  with
  | Dune_scheduler.Shutdown.E Requested -> ()
  | Dune_scheduler.Shutdown.E (Signal _) -> exit 130
  | Dune_scheduler.Shutdown.E (Failure | Timeout)
  | Dune_util.Report_error.Already_reported -> exit 1
;;
