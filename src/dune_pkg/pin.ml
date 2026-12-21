open Import
module Pin_stanza = Dune_lang.Pin_stanza
module Dune_project = Dune_lang.Dune_project
module Package = Pin_stanza.Package

let local_package_of_pin (t : Pin_stanza.Package.t) ~url ~origin =
  { Local_package.url
  ; version = Option.value ~default:Package_version.dev t.version
  ; loc = t.loc
  ; origin
  ; name = t.name
  }
;;

module DB = struct
  type context =
    | Workspace
    | Project of { dir : Path.Source.t }

  type nonrec t =
    { all : Pin_stanza.t list (* we keep this for [encode] *)
    ; map : (Local_package.pin * context) Package_name.Map.t
    ; context : context
    }

  let empty = { all = []; map = Package_name.Map.empty; context = Workspace }
  let to_dyn = Dyn.opaque
  let hash = Poly.hash
  let equal = Poly.equal

  let add_opam_pins t pins =
    let pins = Pinned_package.collect pins in
    { t with
      map =
        Package_name.Map.fold pins ~init:t.map ~f:(fun (pin : Local_package.pin) acc ->
          (match pin.origin with
           | Pin_stanza -> Code_error.raise "add_opam_pins: can only pin opam packages" []
           | Opam_file -> ());
          Package_name.Map.update acc pin.name ~f:(function
            | None -> Some (pin, t.context)
            | Some _ as x -> x))
    }
  ;;

  let of_stanza ~dir pins =
    let context = Project { dir } in
    { all = Pin_stanza.Project.all pins
    ; context
    ; map =
        Pin_stanza.Project.map pins
        |> Package_name.Map.map ~f:(fun (url, pkg) ->
          let pkg = local_package_of_pin pkg ~url ~origin:Pin_stanza in
          pkg, context)
    }
  ;;

  let super_context ((_, ctx) as x) ((_, ctx') as x') =
    match ctx, ctx' with
    | Workspace, Workspace -> Code_error.raise "more than one workspace context" []
    | Workspace, _ -> Ok x
    | _, Workspace -> Ok x'
    | Project { dir }, Project { dir = dir' } ->
      if Path.Source.equal dir dir'
      then
        Code_error.raise
          "two projects in the same directory in the workspace"
          [ "dir", Path.Source.to_dyn dir ]
      else if Path.Source.is_descendant dir ~of_:dir'
      then Ok x'
      else if Path.Source.is_descendant dir' ~of_:dir
      then Ok x
      else Error ()
  ;;

  let combine_exn t { all; map; context } =
    { all = t.all @ all
    ; map =
        Package_name.Map.union t.map map ~f:(fun name lhs rhs ->
          match super_context lhs rhs with
          | Ok res -> Some res
          | Error () ->
            let pin = fst lhs in
            User_error.raise
              ~loc:pin.loc
              [ Pp.textf
                  "package %S is defined in more than one source"
                  (Package_name.to_string name)
              ; Pp.textf "it is also defined in %s" (Loc.to_file_colon_line (fst rhs).loc)
              ])
    ; context
    }
  ;;

  let filter_compilers t =
    { t with
      all =
        List.filter_map t.all ~f:(fun pin ->
          match
            List.filter pin.packages ~f:(fun (pkg : Package.t) ->
              Dev_tool.is_compiler_package pkg.name)
          with
          | [] -> None
          | packages -> Some { pin with packages })
    ; map =
        Package_name.Map.filteri t.map ~f:(fun name _ ->
          Dev_tool.is_compiler_package name)
    }
  ;;

  module Workspace = struct
    type nonrec t = Local_package.pin Package_name.Map.t String.Map.t

    let empty = String.Map.empty

    let of_stanza pins =
      Dune_lang.Pin_stanza.Workspace.map pins
      |> String.Map.map ~f:(fun map ->
        Package_name.Map.map map ~f:(fun (url, package) ->
          local_package_of_pin package ~url ~origin:Pin_stanza))
    ;;

    let extract (t : t) ~names =
      let map =
        List.concat_map names ~f:(fun (loc, name) ->
          match String.Map.find t name with
          | None -> User_error.raise ~loc [ Pp.textf "pin %S doesn't exist" name ]
          | Some packages ->
            Package_name.Map.to_list_map packages ~f:(fun name package ->
              name, (package, Workspace)))
        |> Pin_stanza.package_map_of_list ~loc:(fun ((pin : Local_package.pin), _) ->
          pin.loc)
      in
      { all = []; map; context = Workspace }
    ;;

    let equal = String.Map.equal ~equal:Poly.equal
    let to_dyn = Dyn.opaque
    let hash = Poly.hash
  end
end

module Scan_project = struct
  type t =
    read:(Path.Source.t -> string option Fiber.t)
    -> files:Filename.Array.Set.t
    -> (DB.t * Local_package.t Package_name.Map.t) option Fiber.t

  type state =
    { traversed :
        (OpamUrl.t, (DB.t * Local_package.t Package_name.Map.t) option) Fiber.Cache.t
    }

  let make_state () = { traversed = Fiber.Cache.create (module OpamUrl) }

  let eval_url t state (loc, url) =
    Fiber.Cache.find_or_add state.traversed url ~f:(fun () ->
      let open Fiber.O in
      let* mount = Mount.of_opam_url loc url in
      let* files =
        Mount.readdir mount Path.Local.root
        >>| Filename.Map.filter ~f:(function
          | `File -> true
          | `Dir -> false)
        >>| Filename.Map.keys
        >>| Filename.Array.Set.of_sorted_list
      in
      let read path = Mount.read mount (Path.Source.to_local path) in
      t ~read ~files)
  ;;
end

open DB

module Stack : sig
  type t

  val empty : t
  val pp : t -> _ Pp.t
  val is_prefix : t -> prefix:t -> bool
  val push : t -> Local_package.pin -> t
end = struct
  module Id = Id.Make ()

  type element =
    { id : Id.t
    ; pin : Local_package.pin
    }

  type t = element list

  let empty = []

  let is_prefix (t : t) ~(prefix : t) =
    match prefix with
    | [] -> true
    | p :: _ -> List.mem t p ~equal:(fun x y -> Id.equal x.id y.id)
  ;;

  let pp (t : t) =
    Pp.chain t ~f:(fun { pin; _ } ->
      Pp.textf
        "URL %s for package %s in %s"
        (OpamUrl.to_string (snd pin.url))
        (Package_name.to_string pin.name)
        (Loc.to_file_colon_line pin.loc))
  ;;

  let push (t : t) (package : Local_package.pin) : t =
    { id = Id.gen (); pin = package } :: t
  ;;
end

let resolve (t : DB.t) ~(scan_project : Scan_project.t)
  : Resolved_package.t Package_name.Map.t Fiber.t
  =
  let open Fiber.O in
  let* () = Fiber.return () in
  (* Assigned packages cannot be traversed because we already assigned
     them to a source.
     Invariant: a workspace's pins are assigned before all of its children *)
  let assigned = ref Package_name.Map.empty in
  (* The concrete opam metadata we determined for every assigned package. *)
  let resolved = ref Package_name.Map.empty in
  let mark_resolved name resolved_package =
    resolved := Package_name.Map.add_exn !resolved name resolved_package
  in
  let assign (stack : Stack.t) (package : Local_package.pin) =
    match Package_name.Map.find !assigned package.name with
    | None ->
      assigned := Package_name.Map.add_exn !assigned package.name (package, stack);
      `Continue
    | Some (assigned, prefix) ->
      if
        Stack.is_prefix stack ~prefix
        || (OpamUrl.equal (snd assigned.url) (snd package.url)
            && Package_version.equal package.version assigned.version)
      then `Skip
      else
        (* CR-rgrinberg: we need to cancel all the other fibers *)
        User_error.raise
          ~loc:package.loc
          [ Pp.textf
              "package %s is assigned more than once"
              (Package_name.to_string package.name)
          ; Pp.textf
              "it's already assigned to %s at:"
              (OpamUrl.to_string (snd package.url))
          ; Pp.verbatim (Loc.to_file_colon_line assigned.loc)
          ; Pp.text "prefix"
          ; Stack.pp prefix
          ; Pp.text "stack"
          ; Stack.pp stack
          ]
  in
  let pinned_via_opam stack (package : Local_package.pin) =
    let* resolved_package = Pinned_package.resolve_package package in
    mark_resolved package.name resolved_package;
    Resolved_package.opam_file resolved_package
    |> OpamFile.OPAM.pin_depends
    |> List.filter_map ~f:(fun (pkg, url) ->
      let name = Package_name.of_opam_package_name (OpamPackage.name pkg) in
      let package =
        let version =
          OpamPackage.version pkg |> Package_version.of_opam_package_version
        in
        { Local_package.url = package.loc, url
        ; version
        ; name
        ; loc = package.loc
        ; origin = Opam_file
        }
      in
      let stack = Stack.push stack package in
      match assign stack package with
      | `Skip -> None
      | `Continue -> Some package)
    |> Fiber.parallel_iter ~f:(fun package ->
      Pinned_package.resolve_package package >>| mark_resolved package.name)
  in
  let pinned_via_dune packages (package : Local_package.pin) =
    match Package_name.Map.find packages package.name with
    | None ->
      User_error.raise
        ~loc:package.loc
        [ Pp.textf
            "package %s doesn't exist in source %s"
            (Package_name.to_string package.name)
            (OpamUrl.to_string (snd package.url))
        ]
    | Some (local_package : Local_package.t) ->
      let resolved_package =
        let opam_file =
          local_package
          |> Local_package.to_opam_file
          |> OpamFile.OPAM.with_url (OpamFile.URL.create (snd package.url))
        in
        let opam_package =
          OpamPackage.create
            (Package_name.to_opam_package_name package.name)
            (Package_version.to_opam_package_version package.version)
        in
        Resolved_package.local_package
          ~command_source:local_package.command_source
          (package.loc, opam_file)
          opam_package
      in
      mark_resolved package.name resolved_package
  in
  let eval_url =
    let state = Scan_project.make_state () in
    Scan_project.eval_url scan_project state
  in
  let rec loop (stack : Stack.t) t =
    Package_name.Map.values t.map
    |> List.filter_map ~f:(fun (package, _) ->
      match assign stack package with
      | `Skip -> None
      | `Continue -> Some package)
    |> Fiber.parallel_iter ~f:(fun (package : Local_package.pin) ->
      let stack = Stack.push stack package in
      match package.origin with
      | Opam_file -> pinned_via_opam stack package
      | Pin_stanza ->
        eval_url package.url
        >>= (function
         | None -> pinned_via_opam stack package
         | Some (pins, packages) ->
           pinned_via_dune packages package;
           loop stack pins))
  in
  let+ () = loop Stack.empty t in
  !resolved
;;

module Project = struct
  let collect project packages =
    let dir = Dune_project.root project in
    let pins = Dune_project.pins project in
    DB.add_opam_pins (DB.of_stanza ~dir pins) packages
  ;;

  let collect_all projects =
    List.fold_left projects ~init:DB.empty ~f:(fun acc (project, packages) ->
      DB.combine_exn acc (collect project packages))
  ;;

  module Memo_package_name = Memo.Map (Package_name.Map)

  let resolve project_pins =
    let scan_project ~read ~files =
      let open Memo.O in
      let read file = Memo.of_reproducible_fiber (read file) in
      Dune_project.gen_load
        ~read:(fun file ->
          read file
          >>| function
          | Some contents -> contents
          | None ->
            Code_error.raise "expected file to exist" [ "file", Path.Source.to_dyn file ])
        ~files
        ~dir:Path.Source.root
        ~infer_from_opam_files:false
        ~load_opam_file_with_contents:Opam_file.load_opam_file_with_contents
      >>= (function
       | None -> Memo.return None
       | Some project ->
         let+ packages =
           Dune_project.including_hidden_packages project
           |> Memo_package_name.parallel_map ~f:(fun _ pkg ->
             let+ template =
               match Local_package.template_file pkg with
               | None -> Memo.return None
               | Some file -> read file >>| Option.map ~f:(fun contents -> file, contents)
             in
             Local_package.of_package project pkg ~template)
         in
         Some (collect project packages, packages))
      |> Memo.run
    in
    resolve project_pins ~scan_project
  ;;
end
