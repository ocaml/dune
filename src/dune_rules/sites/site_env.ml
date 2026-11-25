open Import
open Memo.O

let dune_dir_locations_env_var =
  Env.Var.of_string Dune_site_private.dune_dir_locations_env_var
;;

let dune_sites_env ~default_ocamlpath ~stdlib =
  [ Dune_site_private.dune_ocaml_stdlib_env_var, Path.to_absolute_filename stdlib
  ; ( Dune_site_private.dune_ocaml_hardcoded_env_var
    , List.map ~f:Path.to_absolute_filename default_ocamlpath
      |> String.concat ~sep:(Char.escaped Findlib_config.ocamlpath_sep) )
  ; ( Dune_site_private.dune_sourceroot_env_var
    , Path.to_absolute_filename (Path.source Path.Source.root) )
  ]
  |> String.Map.of_list_exn
  |> Env.of_string_map
;;

let sites_by_context =
  let add_site m pkg site section =
    Package.Name.Map.update m pkg ~f:(fun sites ->
      Some (Site.Map.set (Option.value sites ~default:Site.Map.empty) site section))
  in
  Memo.create
    "site-package-sites"
    ~input:(module Context_name)
    ~cutoff:
      (Package.Name.Map.equal
         ~equal:(Section.Map.equal ~equal:(List.equal Site.Infix.( = ))))
    (fun context ->
       let* stanzas = Dune_load.dune_files context
       and* packages = Dune_load.packages () in
       let declared_sites =
         Package.Name.Map.filter_map packages ~f:(fun package ->
           let sites = Package.sites package in
           Option.some_if (not (Site.Map.is_empty sites)) sites)
       in
       let+ sites =
         (* A stanza may also refer to a site in an external package. *)
         Dune_file.Memo_fold.fold_static_stanzas
           stanzas
           ~init:declared_sites
           ~f:(fun _ stanza acc ->
             match Stanza.repr stanza with
             | Install_conf.T { section = _, Site { pkg; site; loc }; _ }
             | Plugin.T { site = loc, (pkg, site); _ } ->
               Package_db.find_package context pkg
               >>| (function
                | None -> acc
                | Some package ->
                  let section =
                    Package_db.section_of_any_package_site package pkg loc site
                  in
                  add_site acc pkg site section)
             | _ -> Memo.return acc)
       in
       Package.Name.Map.map sites ~f:(fun sites ->
         Site.Map.foldi sites ~init:Section.Map.empty ~f:(fun site section acc ->
           Section.Map.Multi.cons acc section site)))
  |> Memo.exec
;;

type location =
  { package : string
  ; section : Section.t
  ; dir : Path.Build.t
  ; sites : Site.t list
  }

let locations ~root package_sites =
  let roots = Install.Roots.opam_from_prefix root ~relative:Path.Build.relative in
  Package.Name.Map.foldi package_sites ~init:[] ~f:(fun pkg sections acc ->
    let paths = Install.Paths.make ~relative:Path.Build.relative ~package:pkg ~roots in
    let package = Package.Name.to_string pkg in
    Section.Map.foldi sections ~init:acc ~f:(fun section sites acc ->
      { package; section; dir = Install.Paths.get paths section; sites } :: acc))
;;

let location_entries locations =
  List.map locations ~f:(fun { package; section; dir; _ } ->
    let dir = Path.to_absolute_filename (Path.build dir) in
    { Dune_site_private.package; section; dir })
;;

let add_locations env = function
  | [] -> Env.remove env ~var:dune_dir_locations_env_var
  | entries ->
    let seen = Stdlib.Hashtbl.create 16 in
    let entries =
      List.filter entries ~f:(fun entry ->
        if Stdlib.Hashtbl.mem seen entry
        then false
        else (
          Stdlib.Hashtbl.add seen entry ();
          true))
    in
    Env.add
      env
      ~var:dune_dir_locations_env_var
      ~value:(Dune_site_private.encode_dune_dir_locations entries)
;;

let merge_install_envs base overlay =
  let env = Install.Roots.extend_env_concat_path_vars base overlay in
  let var = dune_dir_locations_env_var in
  match Env.get overlay var, Env.get base var with
  | Some "", Some fallback -> Env.add env ~var ~value:fallback
  | Some _, Some "" | None, _ | _, None -> env
  | Some locations, Some fallback ->
    let open Dune_site_private in
    (match decode_dune_dir_locations locations, decode_dune_dir_locations fallback with
     | Some locations, Some fallback -> add_locations env (locations @ fallback)
     | None, _ | _, None | (exception Invalid_argument _) ->
       let value = String.append_with_char locations ~sep:path_sep fallback in
       Env.add env ~var ~value)
;;

let populated_locations ~root entries = function
  | [] -> []
  | locations ->
    let parents =
      let rec add dir parents =
        if Path.Build.equal dir root || Path.Build.Set.mem parents dir
        then parents
        else add (Path.Build.parent_exn dir) (Path.Build.Set.add parents dir)
      in
      (* Directory entries themselves are handled by [covered_by_directory]. *)
      Path.Build.Map.foldi entries ~init:Path.Build.Set.empty ~f:(fun dst _ parents ->
        if Path.Build.equal dst root
        then parents
        else add (Path.Build.parent_exn dst) parents)
    in
    (* A directory target may contain the site. Don't inspect its contents
       just to construct the action environment. *)
    let rec covered_by_directory dir =
      match Path.Build.Map.find entries dir with
      | Some { Install.Entry.kind = Install.Entry.Expanded.Directory; _ } -> true
      | _ ->
        (not (Path.Build.equal dir root))
        && covered_by_directory (Path.Build.parent_exn dir)
    in
    List.filter locations ~f:(fun { dir; sites; _ } ->
      List.exists sites ~f:(fun site ->
        let site_dir = Path.Build.relative dir (Site.to_string site) in
        Path.Build.Set.mem parents site_dir || covered_by_directory site_dir))
;;

let install_env context ~root ~entries =
  if Path.Build.Map.is_empty entries
  then Action_builder.return Env.empty
  else (
    let site_env =
      Memo.lazy_ ~cutoff:Env.equal ~name:"install-layout-site-env" (fun () ->
        let+ sites = sites_by_context context in
        locations ~root sites
        |> populated_locations ~root entries
        |> location_entries
        |> add_locations Env.empty)
    in
    let open Action_builder.O in
    let* env = Action_builder.of_memo (Memo.Lazy.force site_env) in
    if Env.is_empty env
    then Action_builder.return env
    else
      let+ () = Action_builder.env_var dune_dir_locations_env_var in
      env)
;;

let decode_inherited_locations base =
  match Env.get base dune_dir_locations_env_var with
  | None -> []
  | Some var ->
    (match Dune_site_private.decode_dune_dir_locations var with
     | Some s -> s
     | None ->
       User_error.raise
         [ Pp.textf
             "Invalid env var %s=%S"
             Dune_site_private.dune_dir_locations_env_var
             var
         ])
;;

let add_runtime_env context ~base =
  let+ ocaml = Context.ocaml context
  and+ default_ocamlpath = Context.default_ocamlpath context in
  let env =
    Env.extend_env
      base
      (dune_sites_env ~default_ocamlpath ~stdlib:ocaml.lib_config.stdlib_dir)
  in
  add_locations env (decode_inherited_locations env)
;;

let add_staging_locations context ~base =
  let init = decode_inherited_locations base in
  let+ sites = sites_by_context context in
  let root = Install.Context.dir ~context in
  add_locations base (location_entries (locations ~root sites) @ init)
;;
