open Import
open Memo.O

module Program = struct
  type t =
    { name : string
    ; main_module_name : Module_name.t
    ; loc : Loc.t
    }
end

module Linkage = struct
  type mode =
    | Ocaml of Link_mode.t
    | Jsoo of Js_of_ocaml.Mode.t

  type t =
    { mode : mode
    ; ext : Filename.Extension.t
    ; flags : string list
    ; has_launcher : bool
      (** The output is a bytecode executable whose header runs [ocamlrun] *)
    }

  let byte =
    { mode = Ocaml Byte; ext = Filename.Extension.bc; flags = []; has_launcher = true }
  ;;

  let byte_for_jsoo ocaml_version =
    { mode = Ocaml Byte_for_jsoo
    ; ext = Filename.Extension.of_string_exn ".bc-for-jsoo"
    ; flags =
        ([ "-no-check-prims"; "-noautolink" ]
         @
         if Ocaml.Version.supports_bytecode_hints ocaml_version
         then [ "-bytecode-hints" ]
         else [])
    ; has_launcher = false
    }
  ;;

  let native =
    { mode = Ocaml Native
    ; ext = Filename.Extension.exe
    ; flags = []
    ; has_launcher = false
    }
  ;;

  let is_native x =
    match x.mode with
    | Ocaml Native -> true
    | _ -> false
  ;;

  let is_jsoo ~mode x =
    match x.mode with
    | Jsoo m -> Js_of_ocaml.Mode.equal mode m
    | _ -> false
  ;;

  let is_byte_without_stubs x =
    match x.mode with
    | Ocaml Byte ->
      (* [-output-complete-obj] links the foreign stubs in. *)
      not (List.mem x.flags "-output-complete-obj" ~equal:String.equal)
    | _ -> false
  ;;

  let custom_with_ext ~ext ocaml_version =
    { mode = Ocaml Byte_with_stubs_statically_linked_in
    ; ext
    ; flags = [ Ocaml.Version.custom_or_output_complete_exe ocaml_version ]
    ; has_launcher = false
    }
  ;;

  let custom = custom_with_ext ~ext:Filename.Extension.exe

  let native_or_custom (ocaml : Ocaml_toolchain.t) =
    match ocaml.ocamlopt with
    | Error _ -> custom ocaml.version
    | Ok _ -> native
  ;;

  let js =
    { mode = Jsoo JS
    ; ext = Js_of_ocaml.Ext.exe ~mode:JS
    ; flags = []
    ; has_launcher = false
    }
  ;;

  let wasm =
    { mode = Jsoo Wasm
    ; ext = Js_of_ocaml.Ext.exe ~mode:Wasm
    ; flags = []
    ; has_launcher = false
    }
  ;;

  let is_plugin t =
    let plugin_exts = List.map Mode.all ~f:Mode.plugin_ext in
    List.mem plugin_exts t.ext ~equal:Filename.Extension.equal
  ;;

  let c_flags = [ "-output-obj" ]
  let o_flags = [ "-output-complete-obj" ]
  let so_flags_windows = o_flags
  let so_flags_unix = [ "-output-complete-obj"; "-runtime-variant"; "_pic" ]
  let cmxs_flags = [ "-shared" ]
  let cma_flags = [ "-a" ]

  let of_user_config
        (ocaml : Ocaml_toolchain.t)
        ~dynamically_linked_foreign_archives
        ~loc
        (m : Executables.Link_mode.t)
    =
    match m with
    | Jsoo JS -> js
    | Jsoo Wasm -> wasm
    | _ ->
      let link_mode : Link_mode.t =
        match m with
        | Byte_complete -> Byte_with_stubs_statically_linked_in
        | Other { mode; _ } ->
          (match mode with
           | Byte ->
             if dynamically_linked_foreign_archives
             then Byte
             else
               (* When [dynamically_linked_foreign_archives] is set to [false] in
                  the workspace, we link in all stub archives statically into the
                  runtime system. *)
               Byte_with_stubs_statically_linked_in
           | Native -> Native
           | Best ->
             if Result.is_ok ocaml.ocamlopt
             then Native
             else Byte_with_stubs_statically_linked_in)
        | Jsoo _ -> assert false (* Handled above *)
      in
      let ext =
        let lib_config = ocaml.lib_config in
        Executables.Link_mode.extension
          m
          ~loc
          ~ext_obj:lib_config.ext_obj
          ~ext_dll:lib_config.ext_dll
      in
      let flags =
        match m with
        | Byte_complete -> [ Ocaml.Version.custom_or_output_complete_exe ocaml.version ]
        | Other { kind; _ } ->
          (match kind with
           | C -> c_flags
           | Exe ->
             (match link_mode with
              | Byte_with_stubs_statically_linked_in ->
                [ Ocaml.Version.custom_or_output_complete_exe ocaml.version ]
              | _ -> [])
           | Object -> o_flags
           | Plugin ->
             (match link_mode with
              | Native -> cmxs_flags
              | _ -> cma_flags)
           | Shared_object ->
             let so_flags =
               let os_type = Ocaml_config.os_type ocaml.ocaml_config in
               if os_type = Win32 then so_flags_windows else so_flags_unix
             in
             (match link_mode with
              | Native ->
                (* The compiler doesn't pass these flags in native mode. This
                   looks like a bug in the compiler. *)
                let native_c_libraries =
                  Ocaml_config.native_c_libraries ocaml.ocaml_config
                in
                List.concat_map native_c_libraries ~f:(fun flag -> [ "-cclib"; flag ])
                @ so_flags
              | Byte | Byte_for_jsoo | Byte_with_stubs_statically_linked_in -> so_flags))
        | Jsoo _ -> assert false (* Handled above *)
      in
      let has_launcher =
        match m, link_mode with
        | Other { kind = Exe; _ }, Byte -> true
        | _, _ -> false
      in
      { ext; mode = Ocaml link_mode; flags; has_launcher }
  ;;
end

let exe_path_from_name cctx ~name ~(linkage : Linkage.t) =
  Path.Build.relative
    (Compilation_context.dir cctx)
    (name ^ Filename.Extension.to_string linkage.ext)
;;

let link_exe
      ~loc
      ~name
      ~(linkage : Linkage.t)
      ~linkage_mode
      ~cm_files
      ~link_time_code_gen
      ~promote
      ~link_args
      ~o_files
      ?(sandbox = Sandbox_config.default)
      ~env
      cctx
  =
  let sctx = Compilation_context.super_context cctx in
  let ctx = Super_context.context sctx in
  let dir = Compilation_context.dir cctx in
  let mode = Link_mode.mode linkage_mode in
  let exe = exe_path_from_name cctx ~name ~linkage in
  let action_with_targets =
    let ocaml_flags = Ocaml_flags.get (Compilation_context.flags cctx) (Ocaml mode) in
    let prefix =
      Cm_files.top_sorted_objects_and_cms cm_files ~mode |> Action_builder.dyn_paths_unit
    in
    let open Action_builder.With_targets.O in
    (* NB. Below we take care to pass [link_args] last on the command-line for
       the following reason: [link_args] contains the list of foreign libraries
       being linked into the executable; on some systems (eg Linux), the linker
       discards symbols of libraries passed on the command-line if those symbols
       have not yet been referenced when the library is processed (even if they
       are referenced by objects coming later on the command-line). In
       particular, this can cause the link operation to fail if some of the
       symbols in the foreign libraries are referenced only from foreign stubs
       (which are in [o_files]) if [o_files] appears after [link_args].

       While this fix works, more principled solutions should be explored:

       - Having foreign stubs declare dependencies on foreign libraries
         explicitly in the dune file.

       - Implicitly declaring a dependency of all foreign stubs on all foreign
         libraries.

       In each case, we could then pass the argument in dependency order, which
       would provide a better fix for this issue. *)
    let ocaml = Compilation_context.ocaml cctx in
    Action_builder.with_no_targets prefix
    >>> Command.run
          ~dir:(Path.build (Context.build_dir ctx))
          ~sandbox
          ~env:Action_builder.O.(env >>= Ocaml_runtime_env.toolchain sctx ~dir)
          ~forbid_action_runner:true
          (Ocaml_toolchain.compiler ocaml mode)
          [ As
              (if
                 linkage.has_launcher
                 && Ocaml_config.supports_runtime_search ocaml.ocaml_config
               then [ "-runtime-search"; "enable" ]
               else [])
          ; Command.Args.dyn ocaml_flags
          ; A "-o"
          ; Target exe
          ; As linkage.flags
          ; Resolve.args
              (let open Resolve.O in
               let+ { Link_time_code_gen.to_link; force_linkall } = link_time_code_gen in
               Command.Args.S
                 [ As (if force_linkall then [ "-linkall" ] else [])
                 ; Lib_flags.Lib_and_module.L.link_flags
                     sctx
                     to_link
                     ~lib_config:ocaml.lib_config
                     ~mode:linkage_mode
                 ])
          ; Deps o_files
          ; Dyn
              (let top_sorted_cms = Cm_files.top_sorted_cms cm_files ~mode in
               Action_builder.map top_sorted_cms ~f:(fun x -> Command.Args.Deps x))
          ; Dyn link_args
          ]
  in
  let* mode =
    let sctx = Compilation_context.super_context cctx in
    let* expander = Super_context.expander sctx ~dir in
    Rule_mode_expand.expand_optional_promote ~expander ~dir promote
  in
  Super_context.add_rule sctx ~loc ~dir ~mode action_with_targets
;;

let link_js
      ~name
      ~loc
      ~obj_dir
      ~top_sorted_modules
      ~link_args
      ~promote
      ~link_time_code_gen
      ~jsoo_mode
      ~standalone_runtime
      cctx
  =
  let in_context =
    Compilation_context.js_of_ocaml cctx
    |> Js_of_ocaml.Mode.Pair.select ~mode:jsoo_mode
    |> Option.value ~default:Js_of_ocaml.In_context.default
  in
  let src =
    let ocaml = Compilation_context.ocaml cctx in
    exe_path_from_name cctx ~name ~linkage:(Linkage.byte_for_jsoo ocaml.version)
  in
  let linkall =
    Action_builder.bind link_args ~f:(fun cmd ->
      let open Action_builder.O in
      let+ l =
        Command.expand_no_targets ~dir:(Path.build (Compilation_context.dir cctx)) cmd
      in
      Appendable_list.exists l ~f:(String.equal "-linkall"))
  in
  Jsoo_rules.build_exe
    cctx
    ~loc
    ~obj_dir
    ~in_context
    ~src
    ~top_sorted_modules
    ~promote
    ~link_time_code_gen
    ~linkall
    ~jsoo_mode
    ~standalone_runtime
;;

type dep_graphs = { for_exes : Module.t list Action_builder.t list }

let link_many
      ?(link_args = Action_builder.return Command.Args.empty)
      ?o_files
      ?(embed_in_plugin_libraries = [])
      ?sandbox
      ~env
      ~programs
      ~linkages
      ~promote
      cctx
  =
  let o_files =
    match o_files with
    | None -> Mode.Map.empty
    | Some o_files -> o_files
  in
  let modules = Compilation_context.modules cctx in
  let* link_time_code_gen = Link_time_code_gen.handle_special_libs cctx in
  (* Build shared jsoo standalone runtimes (one per mode) *)
  let* (shared_runtimes : Jsoo_rules.standalone_runtime option Js_of_ocaml.Mode.Pair.t) =
    let in_context_for jsoo_mode =
      Compilation_context.js_of_ocaml cctx
      |> Js_of_ocaml.Mode.Pair.select ~mode:jsoo_mode
      |> Option.value ~default:Js_of_ocaml.In_context.default
    in
    let loc =
      match programs with
      | p :: _ -> p.Program.loc
      | [] -> Loc.none
    in
    let+ js =
      if List.exists linkages ~f:(Linkage.is_jsoo ~mode:JS)
      then
        Jsoo_rules.build_standalone_runtime
          cctx
          ~loc
          ~in_context:(in_context_for JS)
          ~jsoo_mode:JS
      else Memo.return None
    and+ wasm =
      if List.exists linkages ~f:(Linkage.is_jsoo ~mode:Wasm)
      then
        Jsoo_rules.build_standalone_runtime
          cctx
          ~loc
          ~in_context:(in_context_for Wasm)
          ~jsoo_mode:Wasm
      else Memo.return None
    in
    { Js_of_ocaml.Mode.Pair.js; wasm }
  in
  let+ for_exes =
    Memo.parallel_map programs ~f:(fun { Program.name; main_module_name; loc } ->
      let top_sorted_modules =
        let main =
          match Modules.With_vlib.find modules main_module_name with
          | Some m -> m
          | None ->
            Code_error.raise
              "link_many: unable to find module"
              [ "main_module_name", Module_name.to_dyn main_module_name
              ; "modules", Modules.With_vlib.to_dyn modules
              ]
        in
        Dep_graph.top_closed_implementations
          (Compilation_context.dep_graphs cctx).impl
          [ main ]
      in
      let cm_files =
        let ocaml = Compilation_context.ocaml cctx in
        let obj_dir = Compilation_context.obj_dir cctx in
        Cm_files.make
          ~obj_dir
          ~modules
          ~top_sorted_modules
          ~ext_obj:ocaml.lib_config.ext_obj
          ()
      in
      let+ () =
        Memo.parallel_iter linkages ~f:(fun linkage ->
          match linkage.Linkage.mode with
          | Jsoo jsoo_mode ->
            let obj_dir = Compilation_context.obj_dir cctx in
            let standalone_runtime =
              Js_of_ocaml.Mode.Pair.select ~mode:jsoo_mode shared_runtimes
            in
            link_js
              ~loc
              ~name
              ~obj_dir
              ~top_sorted_modules
              ~promote
              ~link_args
              cctx
              ~link_time_code_gen
              ~jsoo_mode
              ~standalone_runtime
          | Ocaml linkage_mode ->
            let* link_time_code_gen =
              match Linkage.is_plugin linkage with
              | false -> Memo.return link_time_code_gen
              | true ->
                let cc =
                  Compilation_context.for_plugin_executable
                    cctx
                    ~embed_in_plugin_libraries
                in
                Link_time_code_gen.handle_special_libs cc
            in
            let link_args, o_files =
              let select_o_files = Mode.Map.Multi.for_only ~and_all:true o_files in
              match linkage_mode with
              | Native -> link_args, select_o_files Mode.Native
              | Byte | Byte_for_jsoo | Byte_with_stubs_statically_linked_in ->
                link_args, select_o_files Mode.Byte
            in
            link_exe
              cctx
              ~loc
              ~name
              ~linkage
              ~linkage_mode
              ~cm_files
              ~link_time_code_gen
              ~promote
              ~link_args
              ~o_files
              ?sandbox
              ~env)
      in
      top_sorted_modules)
  in
  { for_exes }
;;

let build_and_link_many
      ?link_args
      ?o_files
      ?embed_in_plugin_libraries
      ?sandbox
      ~env
      ~programs
      ~linkages
      ~promote
      cctx
  =
  let* () = Module_compilation.build_all cctx in
  let* () =
    Memo.when_ (Compilation_context.bin_annot cctx) (fun () ->
      Ocaml_index.cctx_rules cctx)
  in
  link_many
    ?link_args
    ?o_files
    ?embed_in_plugin_libraries
    ?sandbox
    ~env
    ~programs
    ~linkages
    ~promote
    cctx
;;

let build_and_link
      ?link_args
      ?o_files
      ?embed_in_plugin_libraries
      ?sandbox
      ~env
      ~program
      ~linkages
      ~promote
      cctx
  =
  build_and_link_many
    ?link_args
    ?o_files
    ?embed_in_plugin_libraries
    ?sandbox
    ~env
    ~programs:[ program ]
    ~linkages
    ~promote
    cctx
;;

let exe_path cctx ~(program : Program.t) ~linkage =
  exe_path_from_name cctx ~name:program.name ~linkage
;;
