open Import
module Diagnostic = Dune_rpc.Diagnostic
module Compound_user_error = Dune_rpc.Compound_user_error

let absolutize_paths (loc : Loc.t) =
  let make_path name = Path.to_absolute_filename (Path.relative Path.root name) in
  Loc.to_lexbuf_loc loc
  |> Lexbuf.Loc.map_pos ~f:(fun (pos : Lexing.position) ->
    { pos with pos_fname = make_path pos.pos_fname })
;;

let diagnostic_of_error : Build_system_error.t -> Dune_rpc.Diagnostic.t =
  fun m ->
  let dir =
    let dir = Build_system_error.dir m in
    Option.map dir ~f:Path.drop_optional_build_context_maybe_sandboxed
  in
  let make_loc = absolutize_paths in
  let message, related, severity =
    match Build_system_error.description m with
    | `Exn e -> Dune_util.Report_error.user_message e, [], Some Diagnostic.Error
    | `Diagnostic { Compound_user_error.main = message; related; severity } ->
      message, related, Some severity
  in
  let loc =
    Option.bind message.loc ~f:(fun loc ->
      if Loc.is_none loc then None else Some (make_loc loc))
  in
  let id =
    Build_system_error.id m |> Build_system_error.Id.to_int |> Diagnostic.Id.create
  in
  let promotion =
    match Build_system_error.promotion m with
    | None -> []
    | Some { in_source; in_build } ->
      [ { Diagnostic.Promotion.in_source =
            Path.to_absolute_filename (Path.source in_source)
        ; in_build = Path.to_absolute_filename (Path.build in_build)
        }
      ]
  in
  let related =
    List.map related ~f:(fun (related : User_message.t) ->
      { Dune_rpc.Diagnostic.Related.message = User_message.pp_body related
      ; loc = make_loc (Option.value_exn related.loc)
      })
  in
  let message =
    let message =
      match message.context with
      | None | Some "default" | Some ".sandbox" -> message
      | Some context ->
        { message with
          paragraphs =
            Pp.tag User_message.Style.Loc (Pp.textf "Context: %s" context)
            :: message.paragraphs
        }
    in
    User_message.pp_body message
  in
  { Dune_rpc.Diagnostic.severity
  ; id
  ; targets = []
  ; message
  ; loc
  ; promotion
  ; related
  ; directory = Option.map dir ~f:Path.to_absolute_filename
  }
;;
