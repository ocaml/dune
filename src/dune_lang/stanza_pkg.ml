open Import

let listing project packages =
  let longest_pkg =
    String.longest_map packages ~f:(fun p ->
      let name = Package.name p in
      Package.Name.to_string name)
  in
  Pp.enumerate packages ~f:(fun pkg ->
    let name = Package.name pkg in
    Printf.ksprintf
      Pp.verbatim
      "%-*s (because of %s)"
      longest_pkg
      (Package.Name.to_string name)
      (Dune_project.display_path project (Package.opam_file pkg) |> Path.to_string))
;;

let default (project : Dune_project.t) stanza =
  let packages = Dune_project.including_hidden_packages project in
  match Package.Name.Map.values packages with
  | [ pkg ] -> Ok pkg
  | [] ->
    Error
      (User_error.make
         [ Pp.text
             "The current project defines some public elements, but no opam packages are \
              defined."
         ; Pp.text
             "Please add a <package>.opam file at the project root so that these \
              elements are installed into it."
         ])
  | _ :: _ :: _ ->
    Error
      (User_error.make
         [ Pp.text "I can't determine automatically which package this stanza is for."
         ; Pp.text "I have the choice between these ones:"
         ; listing project (Package.Name.Map.values packages)
         ; Pp.textf "You need to add a (package ...) field to this (%s) stanza." stanza
         ])
;;

let default_exn ~loc project stanza =
  match default project stanza with
  | Ok p -> p
  | Error msg -> raise (User_error.E { msg with loc = Some loc })
;;

let validate project (mask : Package_mask.t) ~loc (pkg : Package_id.t) =
  match mask with
  | Inside_package pkg' ->
    if Ordering.is_eq (Package_id.compare pkg pkg')
    then Ok ()
    else
      Error
        (User_error.make
           ~loc
           [ Pp.textf
               "Package %s may not be defined here"
               (Package_name.to_string pkg.name)
           ; Pp.textf
               "The only package that can be defined in this directory is %s because the \
                directory of this stanza is exclusive to this package"
               (Package_name.to_string pkg'.name)
           ])
  | Forbidden_packages by_dir ->
    (match
       Path.Local.Map.to_list by_dir
       |> List.find_map ~f:(fun (dir, id) ->
         Option.some_if (Ordering.is_eq (Package_id.compare id pkg)) dir)
     with
     | None -> Ok ()
     | Some dir ->
       Error
         (User_error.make
            ~loc
            [ Pp.textf
                "Package %s may not be defined here"
                (Package_name.to_string pkg.name)
            ; Pp.textf
                "That package must exist in %s"
                (Dune_project.display_path project dir |> Path.to_string_maybe_quoted)
            ]))
;;

let resolve (project : Dune_project.t) mask (loc, name) =
  let packages = Dune_project.including_hidden_packages project in
  match Package.Name.Map.find packages name with
  | Some pkg ->
    (match validate project mask ~loc (Package.id pkg) with
     | Ok () -> Ok pkg
     | Error e -> Error e)
  | None ->
    let name_s = Package.Name.to_string name in
    if Package.Name.Map.is_empty packages
    then
      Error
        (User_error.make
           ~loc
           [ Pp.text
               "You cannot declare items to be installed without adding a <package>.opam \
                file at the root of your project."
           ; Pp.textf
               "To declare elements to be installed as part of package %S, add a %S file \
                at the root of your project."
               name_s
               (Package.Name.opam_fn name |> Filename.to_string)
           ; Pp.textf
               "Root of the project as discovered by dune: %s"
               (Dune_project.display_path project (Dune_project.root project)
                |> Path.to_string_maybe_quoted)
           ])
    else
      Error
        (User_error.make
           ~loc
           [ Pp.textf "The current scope doesn't define package %S." name_s
           ; Pp.text
               "The only packages for which you can declare elements to be installed in \
                this directory are:"
           ; listing project (Package.Name.Map.values packages)
           ]
           ~hints:
             (User_message.did_you_mean
                name_s
                ~candidates:
                  (Package.Name.Map.keys packages |> List.map ~f:Package.Name.to_string)))
;;

let field_opt ?check project =
  let open Decoder in
  let decode =
    let decode = Package.Name.decode in
    match check with
    | None -> decode
    | Some check -> check >>> decode
  in
  let* mask = Package_mask.decode () in
  map_validate
    (field_o "package" (located decode))
    ~f:(fun pkg ->
      match pkg with
      | None -> Ok None
      | Some ((loc, _name) as name) ->
        resolve project mask name |> Result.map ~f:(fun p -> Some (loc, p)))
;;

let field ~stanza =
  let open Decoder in
  let* project = Dune_project.get_exn () in
  map_validate (field_opt project) ~f:(function
    | None -> default project stanza
    | Some (_, p) -> Ok p)
;;

let field_opt ?check () =
  let open Decoder in
  let* project = Dune_project.get_exn () in
  field_opt ?check project
;;
