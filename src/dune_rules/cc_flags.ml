open Import
open Memo.O

type cc_vendor =
  | Gcc
  | Clang
  | Msvc
  | Mingw
  | Intel
  | Xlc
  | Sun
  | Other of string

type phase =
  | Compile of Ocaml.Version.t
  | Link

let base_cxx_compile_flags version = function
  | Gcc | Clang | Mingw | Intel ->
    "-x"
    :: "c++"
    :: (if Ocaml.Version.add_std_cxx_flag version then [ "-std=gnu++11" ] else [])
  | Msvc -> [ "/TP" ]
  | Xlc | Sun | Other _ -> []
;;

type cxx_stdlib =
  | Libstdcxx
  | Libcxx

let base_cxx_link_flags = function
  | Gcc | Mingw | Intel -> [ "-lstdc++"; "-shared-libgcc" ]
  | Clang -> [ "-lc++" ]
  | Msvc | Xlc | Sun | Other _ -> []
;;

(* Clang uses libc++ on macOS and the BSDs, but libstdc++ on most Linux
   distributions, so the library to link is the one Clang compiles against. *)
let clang_cxx_link_flags = function
  | Some Libstdcxx -> [ "-lstdc++" ]
  | Some Libcxx | None -> [ "-lc++" ]
;;

let fdiagnostics_color = function
  | Gcc | Clang | Mingw | Intel -> [ "-fdiagnostics-color=always" ]
  | _ -> []
;;

let warnings = function
  | Gcc | Clang | Mingw | Intel -> [ "-Wall" ]
  | Msvc -> [ "-W2" ]
  | _ -> []
;;

let header_file_content =
  {|#if defined(_MSC_VER)
msvc
#elif defined(__INTEL_COMPILER)
icc
#elif defined(__MINGW32__)
mingw
#elif defined(__clang_major__) && defined(__clang_minor__)
clang
#elif defined(__GNUC__) && defined(__GNUC_MINOR__)
gcc
#elif defined(__xlc__) && defined(__xlC__)
xlc
#elif defined(__SUNPRO_C)
sunc
#else
unknown
#endif
|}
;;

(* [__has_include] keeps a missing header from failing the probe, which then
   reports an unknown library. *)
let cxx_stdlib_header_file_content =
  {|#if defined(__has_include)
#if __has_include(<cstddef>)
#include <cstddef>
#endif
#endif
#if defined(_LIBCPP_VERSION)
libc++
#elif defined(__GLIBCXX__)
libstdc++
#else
unknown
#endif
|}
;;

type probe =
  | Cc_vendor
  | Cxx_stdlib

let probe_header_file_content = function
  | Cc_vendor -> header_file_content
  | Cxx_stdlib -> cxx_stdlib_header_file_content
;;

module Detect = struct
  module Spec = struct
    type ('path, _) t =
      { c_compiler : 'path
      ; ccomp_type : Ocaml_config.Ccomp_type.t
      ; flags : string list
      ; probe : probe
      }

    let name = "detect-cc-vendor"
    let version = 1
    let bimap t f _ = { t with c_compiler = f t.c_compiler }
    let is_useful_to_memoize = true
    let runs_process = true
    let can_run_in_action_runner = true

    let encode { c_compiler; ccomp_type; flags; probe } path _target =
      Sexp.List
        [ path c_compiler
        ; Atom (Ocaml_config.Ccomp_type.to_string ccomp_type)
        ; List (List.map flags ~f:(fun flag -> Sexp.Atom flag))
        ; Atom (probe_header_file_content probe)
        ]
    ;;

    let args ccomp_type flags probe file =
      let file = Path.to_string file in
      match ccomp_type, probe with
      | Ocaml_config.Ccomp_type.Msvc, Cc_vendor -> [ "/nologo"; "/EP"; file ]
      | Msvc, Cxx_stdlib -> ("/nologo" :: "/EP" :: "/TP" :: flags) @ [ file ]
      | (Cc | Other _), Cc_vendor -> [ "-E"; "-P"; file ]
      | (Cc | Other _), Cxx_stdlib -> ("-x" :: "c++" :: "-E" :: "-P" :: flags) @ [ file ]
    ;;

    let action
          { c_compiler; ccomp_type; flags; probe }
          ~(ectx : Action.context)
          ~(eenv : Action.env)
      =
      let header = Temp.create File ~prefix:"dune-cc-vendor" ~suffix:".h" in
      Fiber.finalize_now
        (fun () ->
           Io.write_file_exn header (probe_header_file_content probe);
           Process.run
             Strict
             c_compiler
             (args ccomp_type flags probe header)
             ~display:!Clflags.display
             ~metadata:ectx.metadata
             ~stdout_to:eenv.stdout_to
             ~stderr_to:eenv.stderr_to
             ~stdin_from:eenv.stdin_from
             ~dir:eenv.working_dir
             ~env:eenv.env
             ?sandbox:ectx.sandbox)
        ~finally:(fun () -> Temp.destroy File header)
    ;;
  end

  include Action_ext.Make (Spec)
end

let parse_cc_vendor cc_vendor =
  match String.trim cc_vendor with
  | "msvc" -> Msvc
  | "icc" -> Intel
  | "mingw" -> Mingw
  | "clang" -> Clang
  | "gcc" -> Gcc
  | "xlc" -> Xlc
  | "sunc" -> Sun
  | s -> Other s
;;

let resolve_c_compiler context ~dir program =
  match Filename.analyze_program_name program with
  | Absolute -> Memo.return (Ok (Path.of_filename_relative_to_initial_cwd program))
  | Relative_to_current_dir -> Memo.return (Ok (Path.relative (Path.build dir) program))
  | In_path ->
    let program = Filename.of_string_exn program in
    (* The rule is shared by every directory of the context, so no package
       scopes it. It looks at the compiler's packages only: a locked package
       built by dune needs this rule, and a package that depends on it cannot
       be built to answer the lookup. *)
    Context.which_narrowed_to_packages
      context
      ~packages:(Only Package.Name.Set.empty)
      program
    >>= (function
     | Some path -> Memo.return (Some path)
     | None -> Context.which_in_path context program)
    >>| (function
     | Some path -> Ok path
     | None ->
       Error
         (Action.Prog.Not_found.create
            ~context:(Context.name context)
            ~program
            ~loc:None
            ()))
;;

let default_cxx_flags ocaml_config =
  Ocaml_config.ocamlc_cflags ocaml_config
  |> List.filter ~f:(fun s -> not (String.starts_with ~prefix:"-std=" s))
;;

(* Environment variables that change the headers the C++ probe finds. *)
let cxx_header_search_env_vars =
  List.map [ "CPATH"; "CPLUS_INCLUDE_PATH" ] ~f:Env.Var.of_string
;;

let probe_action (ctx : Build_context.t) probe =
  let open Memo.O in
  let* context = Context.DB.get ctx.name in
  let* ocaml_config =
    let+ ocaml = Context.ocaml context in
    ocaml.ocaml_config
  in
  let+ action =
    Ocaml_config.c_compiler ocaml_config
    |> resolve_c_compiler context ~dir:ctx.build_dir
    >>| function
    | Error e -> Action.Prog.Not_found.raise e
    | Ok c_compiler ->
      let open Action_builder.O in
      let flags, env_vars =
        match probe with
        | Cc_vendor -> [], []
        | Cxx_stdlib -> default_cxx_flags ocaml_config, cxx_header_search_env_vars
      in
      let+ () = Action_builder.path c_compiler
      and+ () = Action_builder.all_unit (List.map env_vars ~f:Action_builder.env_var)
      and+ env = Action_builder.of_memo (Context.installed_env context) in
      Detect.action
        { c_compiler; ccomp_type = Ocaml_config.ccomp_type ocaml_config; flags; probe }
      |> Action.chdir ctx.build_dir
      |> Action.Full.make
      |> Action.Full.add_env env
  in
  Rule.Anonymous_action.make ~dir:ctx.build_dir action
;;

let check_warn = function
  | Other s ->
    User_warning.emit
      [ Pp.textf
          "Dune was not able to automatically infer the C/C++ compiler in use: \"%s\". \
           Please open an issue on GitHub to help us improve this feature."
          s
      ]
  | _ -> ()
;;

let cc_vendor (ctx : Build_context.t) =
  let open Action_builder.O in
  let+ cc_vendor =
    let open Memo.O in
    probe_action ctx Cc_vendor
    >>= Build_system.execute_action_stdout
    >>| parse_cc_vendor
    |> Action_builder.of_memo
  in
  check_warn cc_vendor;
  cc_vendor
;;

(* The output of the C++ standard library probe ends with the library name,
   after whatever the included header expands to. *)
let parse_cxx_stdlib output =
  let last_line =
    String.split_lines output
    |> List.rev
    |> List.find ~f:(fun line -> not (String.is_empty (String.trim line)))
  in
  match Option.map last_line ~f:String.trim with
  | Some "libstdc++" -> Some Libstdcxx
  | Some "libc++" -> Some Libcxx
  | Some _ | None -> None
;;

let cxx_stdlib (ctx : Build_context.t) =
  let open Memo.O in
  probe_action ctx Cxx_stdlib
  >>= Build_system.execute_action_stdout
  >>| parse_cxx_stdlib
  |> Action_builder.of_memo
;;

let get_flags ~for_ ctx =
  let open Action_builder.O in
  let* cc_vendor = cc_vendor ctx in
  match for_, cc_vendor with
  | Compile version, _ -> Action_builder.return (base_cxx_compile_flags version cc_vendor)
  | Link, Clang ->
    let+ cxx_stdlib = cxx_stdlib ctx in
    clang_cxx_link_flags cxx_stdlib
  | Link, _ -> Action_builder.return (base_cxx_link_flags cc_vendor)
;;
