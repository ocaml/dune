open Import
open Memo.O

module Driver = struct
  module M = struct
    module Info = struct
      let name = Sub_system_name.of_string "ppx.driver"

      type t =
        { loc : Loc.t
        ; flags : Ordered_set_lang.Unexpanded.t
        ; as_ppx_flags : Ordered_set_lang.Unexpanded.t
        ; lint_flags : Ordered_set_lang.Unexpanded.t
        ; main : string
        ; replaces : (Loc.t * Lib_name.t) list
        }

      type Sub_system_info.t += T of t

      let loc t = t.loc

      (* The syntax of the driver sub-system is part of the main dune syntax, so
         we simply don't create a new one.

         If we wanted to make the ppx system an extension, then we would create
         a new one. *)
      let syntax = Stanza.syntax

      open Dune_lang.Decoder

      let decode =
        fields
          (let+ loc = loc
           and+ flags = Ordered_set_lang.Unexpanded.field "flags"
           and+ as_ppx_flags =
             Ordered_set_lang.Unexpanded.field
               "as_ppx_flags"
               ~check:(Dune_lang.Syntax.since syntax (1, 2))
           and+ lint_flags = Ordered_set_lang.Unexpanded.field "lint_flags"
           and+ main = field "main" string
           and+ replaces =
             field "replaces" (repeat (located Lib_name.decode)) ~default:[]
           in
           { loc; flags; as_ppx_flags; lint_flags; main; replaces })
      ;;

      let encode t =
        let open Dune_lang.Encoder in
        let lib (_loc, name) = Lib_name.encode name in
        ( (1, 0)
        , record_fields
          @@ [ field_i "flags" Ordered_set_lang.Unexpanded.encode t.flags
             ; field_i "lint_flags" Ordered_set_lang.Unexpanded.encode t.lint_flags
             ; field "main" string t.main
             ; field_l "replaces" lib t.replaces
             ] )
      ;;
    end

    type t =
      { info : Info.t
      ; lib : Lib.t
      ; replaces : t list Resolve.t
      }

    let desc ~plural = "ppx driver" ^ if plural then "s" else ""
    let desc_article = "a"
    let lib t = t.lib
    let replaces t = t.replaces

    let instantiate ~resolve ~get lib (info : Info.t) =
      let+ replaces =
        Memo.parallel_map info.replaces ~f:(fun ((loc, name) as x) ->
          Resolve.Memo.bind (resolve x) ~f:(fun lib ->
            get ~loc lib
            >>| function
            | Some t -> Resolve.return t
            | None ->
              Resolve.fail
                (User_error.make
                   ~loc
                   [ Pp.textf
                       "%S is not a %s"
                       (Lib_name.to_string name)
                       (desc ~plural:false)
                   ])))
        >>| Resolve.List.all
      in
      { info; lib; replaces }
    ;;

    let public_info t =
      Memo.return
        (let open Resolve.O in
         let+ replaces = t.replaces in
         { Info.loc = t.info.loc
         ; flags = t.info.flags
         ; as_ppx_flags = t.info.as_ppx_flags
         ; lint_flags = t.info.lint_flags
         ; main = t.info.main
         ; replaces =
             List.map2 t.info.replaces replaces ~f:(fun (loc, _) t -> loc, Lib.name t.lib)
         })
    ;;
  end

  include M
  include Sub_system.Register_backend (M)

  (* Where are we called from? *)
  type loc =
    | User_file of Loc.t * (Loc.t * Lib_name.t) list
    | Dot_ppx of Path.Build.t * Lib_name.t list

  let flags t = t.info.flags
  let as_ppx_flags t = t.info.as_ppx_flags
  let lint_flags t = t.info.lint_flags

  let fail loc msg =
    match loc with
    | User_file (loc, _) -> Resolve.fail (User_error.make ~loc [ Pp.text msg ])
    | Dot_ppx (path, pps) ->
      Resolve.fail
        (User_error.make
           ~loc:(Loc.in_file (Path.build path))
           [ Pp.textf
               "Failed to create on-demand ppx rewriter for %s; %s"
               (String.enumerate_and (List.map pps ~f:Lib_name.to_string))
               (String.uncapitalize msg)
           ])
  ;;

  let select libs ~loc =
    select_replaceable_backend libs ~replaces
    >>| Resolve.bind ~f:(function
      | Ok x -> Resolve.return x
      | Error Selection_error.No_backend_found ->
        let msg =
          match
            List.filter_map libs ~f:(fun lib ->
              match Lib_name.to_string (Lib.name lib) with
              | ("ocaml-migrate-parsetree" | "ppxlib" | "ppx_driver") as s -> Some s
              | _ -> None)
          with
          | [] ->
            let pps =
              match loc with
              | User_file (_, pps) -> List.map pps ~f:snd
              | Dot_ppx (_, pps) -> pps
            in
            sprintf
              "No ppx driver were found. It seems that %s %s not compatible with Dune. \
               Examples of ppx rewriters that are compatible with Dune are ones using \
               ocaml-migrate-parsetree, ppxlib or ppx_driver."
              (String.enumerate_and (List.map pps ~f:Lib_name.to_string))
              (match pps with
               | [ _ ] -> "is"
               | _ -> "are")
          | names ->
            sprintf
              "No ppx driver were found.\nHint: Try upgrading or reinstalling %s."
              (String.enumerate_and names)
        in
        fail loc msg
      | Error (Too_many_backends ts) ->
        fail
          loc
          (sprintf
             "Too many incompatible ppx drivers were found: %s."
             (String.enumerate_and
                (List.map ts ~f:(fun t -> Lib_name.to_string (Lib.name (lib t)))))))
  ;;
end

let for_ = Compilation_mode.Ocaml

let build_ppx_driver =
  let flags = Ocaml_flags.of_list [ "-g"; "-w"; "-24" ] in
  fun sctx ~scope ~target ~pps ~pp_names ->
    let* driver_and_libs =
      let ( let& ) t f = Resolve.Memo.bind t ~f in
      let& pps = Resolve.Memo.lift pps in
      let& pps = Lib.closure ~linking:true pps ~for_ in
      Driver.select pps ~loc:(Dot_ppx (target, pp_names))
      >>| Resolve.map ~f:(fun driver -> driver, pps)
      >>|
      (* Extend the dependency stack as we don't have locations at this point *)
      Resolve.push_stack_frame ~human_readable_description:(fun () ->
        Dyn.pp (List [ String "pps"; Dyn.(list Lib_name.to_dyn) pp_names ]))
    in
    (* CR-someday diml: what we should do is build the .cmx/.cmo once and for all
     at the point where the driver is defined. *)
    let dir = Path.Build.parent_exn target in
    let main_module_name =
      Module_name.of_string_allow_invalid (Loc.none, "_ppx")
      |> Module_name.Unchecked.allow_invalid
    in
    let module_ = Module.generated ~kind:Impl ~src_dir:dir ~for_ [ main_module_name ] in
    let* () =
      let ml_source =
        Module.file ~ml_kind:Impl module_ |> Option.value_exn |> Path.as_in_build_dir_exn
      in
      Super_context.add_rule
        sctx
        ~dir
        (Action_builder.write_file_dyn
           ml_source
           (Resolve.read
              (let open Resolve.O in
               let+ driver, _ = driver_and_libs in
               sprintf "let () = %s ()\n" driver.info.main)))
    and* linkages =
      let ctx = Super_context.context sctx in
      let+ ocaml = Context.ocaml ctx in
      (* A library without native code would be left out of a native driver,
         so link the driver in bytecode if any of them is bytecode only. *)
      let byte_only =
        match Resolve.peek driver_and_libs with
        | Error () -> false
        | Ok (_, libs) ->
          List.exists libs ~f:(fun lib ->
            not (Lib_info.modes (Lib.info lib)).ocaml.native)
      in
      [ (if byte_only
         then Exe.Linkage.custom ocaml.version
         else Exe.Linkage.native_or_custom ocaml)
      ]
    and+ cctx =
      let obj_dir = Obj_dir.for_pp ~dir in
      let requires_compile = Resolve.map driver_and_libs ~f:snd in
      let requires_link = Memo.Lazy.of_val requires_compile in
      let opaque = Compilation_context.Explicit false in
      let modules = Modules.With_vlib.singleton_exe module_ in
      Compilation_context.create
        ~super_context:sctx
        ~scope
        ~obj_dir
        ~modules
        ~flags
        ~requires_compile:(Memo.return requires_compile)
        ~user_written_requires:None
        ~requires_link
        ~opaque
        ~js_of_ocaml:(Js_of_ocaml.Mode.Pair.make None)
        ~melange_package_name:None
        ~package:None
        ~bin_annot:false
        for_
    in
    let+ (_ : Exe.dep_graphs) =
      let program : Exe.Program.t =
        { name =
            Path.Build.basename target |> Filename.remove_extension |> Filename.to_string
        ; main_module_name
        ; loc = Loc.none
        }
      in
      Exe.build_and_link
        ~program
        ~linkages
        cctx
        ~promote:None
        ~env:(Action_builder.return Env.empty)
    in
    ()
;;

let get_cookies ~loc ~expander ~lib_name ~compilation_mode ~dune_version libs =
  let expander, library_name_cookie =
    match lib_name with
    | None -> expander, None
    | Some lib_name ->
      let library_name = Lib_name.Local.to_string lib_name in
      let bindings =
        Pform.Map.singleton (Var Library_name) [ Value.String library_name ]
      in
      ( Expander.add_bindings expander ~bindings
      , Some ("library-name", (library_name, library_name)) )
  in
  let compilation_mode_cookie =
    if dune_version >= (3, 26)
    then (
      let value =
        match compilation_mode with
        | Compilation_mode.Ocaml -> "ocaml"
        | Melange -> "melange"
      in
      Some ("compilation-mode", (value, "dune")))
    else None
  in
  let cookies =
    List.concat_map libs ~f:(fun t ->
      let info = Lib.info t in
      let kind = Lib_info.kind info in
      match (kind : Lib_kind.t) with
      | Virtual | Parameter | Dune_file Normal -> []
      | Dune_file (Ppx_rewriter { cookies } | Ppx_deriver { cookies }) ->
        List.map cookies ~f:(fun cookie -> Lib.name t, cookie))
  in
  let+ cookies =
    Memo.List.map cookies ~f:(fun (lib_name, { Lib_kind.Ppx_args.Cookie.name; value }) ->
      let+ value = Expander.No_deps.expand_str expander value in
      name, (value, Lib_name.to_string lib_name))
  in
  List.filter_opt [ library_name_cookie; compilation_mode_cookie ] @ cookies
  |> String.Map.of_list_reducei ~f:(fun name ((val1, lib1) as res) (val2, lib2) ->
    if String.equal val1 val2
    then res
    else
      User_error.raise
        ~loc
        [ Pp.textf
            "%s and %s have inconsistent requests for cookie %S; %s requests %S and %s \
             requests %S"
            lib1
            lib2
            name
            lib1
            val1
            lib2
            val2
        ])
  |> String.Map.to_list_map ~f:(fun name (value, _) ->
    [ "--cookie"; sprintf "%s=%S" name value ])
  |> List.concat
;;

let ppx_driver_and_flags_internal
      context
      ~for_:compilation_mode
      ~dune_version
      ~loc
      ~expander
      ~lib_name
      ~flags
      libs
  =
  let open Action_builder.O in
  let+ flags =
    if dune_version <= (3, 2)
    then Action_builder.List.map ~f:(Expander.expand_str expander) flags
    else
      (* Allow list expansion *)
      Action_builder.List.concat_map flags ~f:(Expander.expand ~mode:Many expander)
      |> Action_builder.map
           ~f:(List.map ~f:(Value.to_string ~dir:(Path.build @@ Expander.dir expander)))
  and+ cookies, closed_libs =
    let* closed_libs = Resolve.Memo.read (Lib.closure libs ~linking:true ~for_) in
    let+ cookies =
      Action_builder.of_memo
        (get_cookies ~loc ~lib_name ~expander ~compilation_mode ~dune_version closed_libs)
    in
    cookies, closed_libs
  and+ ppx_driver_exe = Action_builder.of_memo @@ Ppx_exe.ppx_driver_exe context libs in
  ppx_driver_exe, flags @ cookies, closed_libs
;;

let resolve_pps scope pps = Resolve.Memo.read (Lib.DB.resolve_pps (Scope.libs scope) pps)

let ppx_driver_and_flags
      ctx
      ~for_:compilation_mode
      ~lib_name
      ~expander
      ~scope
      ~loc
      ~flags
      pps
  =
  let open Action_builder.O in
  let* libs = resolve_pps scope pps in
  let* exe, flags, closed_libs =
    let dune_version = Scope.project scope |> Dune_project.dune_version in
    ppx_driver_and_flags_internal
      ctx
      ~for_:compilation_mode
      ~loc
      ~expander
      ~dune_version
      ~lib_name
      ~flags
      libs
  in
  let+ driver =
    Action_builder.of_memo (Driver.select closed_libs ~loc:(User_file (loc, pps)))
    >>= Resolve.read
  in
  exe, driver, flags
;;

let get_ppx_driver ctx ~for_ ~loc ~expander ~scope ~lib_name ~flags pps =
  let open Action_builder.O in
  let* libs = resolve_pps scope pps in
  let dune_version = Scope.project scope |> Dune_project.dune_version in
  let+ exe, flags, _closed_libs =
    ppx_driver_and_flags_internal
      ctx
      ~for_
      ~loc
      ~expander
      ~dune_version
      ~lib_name
      ~flags
      libs
  in
  exe, flags
;;

let ppx_exe ctx ~scope pp = Ppx_exe.get_ppx_exe ctx ~scope [ Loc.none, pp ]
