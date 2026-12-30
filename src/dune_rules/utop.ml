open Import
open Memo.O

let exe_name = "utop"
let utop_dir_basename = Filename.utop_dir_basename

let utop_exe =
  (* Use the [.exe] version. As the utop executable is declared with [(modes
     (byte))], the [.exe] correspond the bytecode linked in custom mode. We do
     that so that it works without hassle when generating a utop for a library
     with C stubs. *)
  Filename.concat
    (Filename.to_string utop_dir_basename)
    (exe_name ^ Filename.Extension.to_string (Mode.exe_ext Mode.Byte))
;;

let source ~dir =
  Toplevel.Source.make
    ~dir:(Path.Build.relative_fname dir utop_dir_basename)
    ~loc:(Loc.in_dir (Path.build dir))
    ~main:"UTop_main.main ();"
    ~name:exe_name
;;

module Libs_and_ppxs =
  Monoid.Product
    (Monoid.Appendable_list (struct
      type t = Lib.t
    end))
    (Monoid.Appendable_list (struct
         type t = Loc.t * Lib_name.t
       end))

module Source_tree_map_reduce = Source_tree.Dir.Make_map_reduce (Memo) (Libs_and_ppxs)

let for_ = Compilation_mode.Ocaml

let add_lib (acc, pps) lib =
  let info = Lib.info lib in
  match (Lib_info.kind info : Lib_kind.t) with
  | Virtual | Parameter | Dune_file Normal -> Appendable_list.cons lib acc, pps
  (* CR-someday art-w: the parametrized libraries in utop follows
      the same schema as Normal library but it needs to be verified once
      parametrized libraries are fully supported. *)
  | Dune_file (Ppx_rewriter _ | Ppx_deriver _) ->
    ( Appendable_list.cons lib acc
    , Appendable_list.cons (Lib_info.loc info, Lib_info.name info) pps )
;;

type db =
  { root : Lib.DB.t
  ; overlay : Lib.DB.t option
  }

let libs_in_scope scope = function
  | None -> Scope.libs scope
  | Some db -> Lib.DB.with_parent db ~parent:(Some (Scope.libs scope))
;;

let add_stanza { root; overlay } ~dir (acc, pps) stanza =
  match Stanza.repr stanza with
  | Library.T l ->
    let+ lib =
      let+ resolve =
        Lib.DB.resolve_when_exists root (l.buildable.loc, Library.best_name l)
      in
      Option.map resolve ~f:Resolve.peek
      (* external lib with a name matching our private name *)
    in
    (match lib with
     | None | Some (Error ()) ->
       acc, pps (* library is defined but outside our scope or is disabled *)
     | Some (Ok lib) ->
       (* still need to make sure that it's not coming from an external
          source *)
       let info = Lib.info lib in
       let src_dir = Lib_info.src_dir info in
       (* Only select libraries that are not implementations.
          Implementations are selected using the default implementation
          feature. *)
       let not_impl = Option.is_none (Lib_info.implements info) in
       if not_impl && Path.is_descendant ~of_:(Path.build dir) src_dir
       then add_lib (acc, pps) lib
       else acc, pps)
  | Executables.T exes ->
    let+ libs =
      let* compile_info =
        let* scope = Scope.DB.find_by_dir dir in
        let* scope = Scope.DB.for_package scope exes.package in
        let db = libs_in_scope scope overlay in
        Scope.resolve_executable_deps scope ~db exes
      in
      let+ available = Lib.Compile.direct_requires compile_info ~for_ in
      Resolve.peek available
    in
    (match libs with
     | Error () -> acc, pps
     | Ok libs -> List.fold_left libs ~init:(acc, pps) ~f:add_lib)
  | _ -> Memo.return (acc, pps)
;;

let libs_and_ppx_under_dir sctx ~db ~dir =
  (match Path.as_in_build_dir dir with
   | None -> Memo.return None
   | Some dir -> Source_file_dir.source_tree_dir ~dir)
  >>= function
  | None -> Memo.return ([], [])
  | Some dir ->
    let build_dir = Context.build_dir (Super_context.context sctx) in
    let+ libs, pps =
      Source_tree_map_reduce.map_reduce
        dir
        ~traverse:Source_dir_status.Set.all
        ~trace_event_name:"Utop rules loading"
        ~f:(fun dir ->
          let dir = Path.Build.append_local build_dir (Source_tree.Dir.source_path dir) in
          Dune_file.stanzas_in_dir dir
          >>= function
          | None -> Memo.return Libs_and_ppxs.empty
          | Some (d : Dune_file.t) ->
            Dune_file.stanzas d
            >>= Memo.List.fold_left ~init:Libs_and_ppxs.empty ~f:(add_stanza db ~dir))
    in
    Appendable_list.to_list libs, Appendable_list.to_list pps
;;

let libs_under_dir sctx ~db ~dir =
  libs_and_ppx_under_dir sctx ~db:{ root = db; overlay = None } ~dir >>| fst
;;

let requires ~loc ~db ~libs =
  let open Resolve.Memo.O in
  (loc, Lib_name.of_string "utop")
  |> Lib.DB.resolve db.root
  >>| (fun utop -> utop :: libs)
  >>= Lib.closure ~linking:true ~for_
;;

let uses_utop_dev_tool context =
  Lock_dir.dev_tools_enabled context
  >>= function
  | false -> Memo.return false
  | true ->
    Lock_dir.tool_of_executable (Pkg_dev_tool.exe_name Utop)
    >>= (function
     | group, _ when not (Workspace.Tool_group.usable_from group context) ->
       Memo.return false
     | _ ->
       Lock_dir.dev_tool_external_lock_dir Utop
       >>= fun path -> Fs_memo.dir_exists (Path.Outside_build_dir.External path))
;;

let utop_findlib_conf =
  Filename.append (Filename.to_string utop_dir_basename) Filename.findlib_conf
;;

(* The library directories of the locked utop package and its dependencies. *)
let utop_ocamlpath =
  Memo.Lazy.create ~name:"utop-ocamlpath" (fun () -> Pkg_rules.dev_tool_ocamlpath Utop)
;;

(* Utop uses findlib at runtime. Give it a findlib.conf pointing to the
   locked library directories instead of relying on the system configuration. *)
let findlib_conf sctx ~dir =
  uses_utop_dev_tool (Context.name (Super_context.context sctx))
  >>= function
  | false ->
    (* If there isn't lockdir don't create the findlib.conf rule. *)
    Memo.return ()
  | true ->
    let path = Path.Build.relative dir utop_findlib_conf in
    let contents =
      Memo.Lazy.force utop_ocamlpath
      >>| String.concat_map ~sep:":" ~f:Path.to_absolute_filename
      >>| sprintf "path=\"%s\""
      |> Action_builder.of_memo
    in
    Action_builder.write_file_dyn path contents |> Super_context.add_rule sctx ~dir
;;

let lib_db sctx ~dir =
  let* scope = Scope.DB.find_by_dir dir in
  let* uses_utop_dev_tool =
    uses_utop_dev_tool (Context.name (Super_context.context sctx))
  in
  match uses_utop_dev_tool with
  | false -> Memo.return { root = Scope.libs scope; overlay = None }
  | true ->
    let* ocamlpath = Memo.Lazy.force utop_ocamlpath in
    let+ overlay = Lib.DB.of_paths (Super_context.context sctx) ~paths:ocamlpath in
    let overlay = Some overlay in
    { root = libs_in_scope scope overlay; overlay }
;;

let setup sctx ~dir =
  let* expander = Super_context.expander sctx ~dir in
  let* scope = Scope.DB.find_by_dir dir in
  let* db = lib_db sctx ~dir in
  let* libs, pps = libs_and_ppx_under_dir sctx ~db ~dir:(Path.build dir) in
  let pps =
    if List.is_empty pps
    then Preprocess.No_preprocessing
    else Preprocess.Pps { loc = Loc.none; pps; flags = []; staged = false }
  in
  let source = source ~dir in
  let loc = Toplevel.Source.loc source in
  let requires = requires ~loc ~db ~libs in
  let requires_link = Memo.lazy_ ~name:"utop-requires-link" (fun () -> requires) in
  let* toplevel =
    Toplevel.make
      ~sctx
      ~scope
      ~dir
      ~source
      ~preprocess:pps
      ~requires_compile:requires
      ~requires_link
      expander
  in
  let* () = findlib_conf sctx ~dir in
  Toplevel.setup_rules toplevel ~linkage:Exe.Linkage.byte
;;

let requires_under_dir sctx ~dir =
  let* db = lib_db sctx ~dir in
  let* libs, _ = libs_and_ppx_under_dir sctx ~db ~dir:(Path.build dir) in
  let loc = Toplevel.Source.loc (source ~dir) in
  requires ~loc ~db ~libs
;;
