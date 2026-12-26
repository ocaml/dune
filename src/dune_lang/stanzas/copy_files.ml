open Import
open Decoder
module Rule = Dune_engine.Rule

type origin =
  | Build
  | Source

type t =
  { add_line_directive : bool
  ; alias : Alias_name.t option
  ; mode : Rule_mode.t
  ; enabled_if : Blang.t
  ; files : String_with_vars.t
  ; only_sources : Blang.t
  ; syntax_version : Syntax.Version.t
  }

include Stanza.Make (struct
    type nonrec t = t

    include Poly
  end)

let decode_only_sources =
  let* blang = peek in
  match blang with
  | Some _ -> Blang.decode
  | None -> return Blang.true_
;;

let unsupported_dependency_glob ~loc name =
  let hints =
    Pp.text "Write the glob pattern directly, for example:"
    :: Pp.verbatim "  (copy_files (files <glob>))"
    ::
    (match name with
     | "glob_files_rec" -> [ Pp.text "Recursive copying is not supported by copy_files." ]
     | _ -> [])
  in
  User_error.raise
    ~loc
    [ Pp.textf
        "The copy_files stanza expects a glob pattern, not the (%s ...) dependency form."
        name
    ]
    ~hints
;;

let files =
  peek_exn
  >>= function
  | List (loc, Atom (_, A ("glob_files" as name)) :: _)
  | List (loc, Atom (_, A ("glob_files_rec" as name)) :: _) ->
    unsupported_dependency_glob ~loc name
  | _ -> String_with_vars.decode
;;

let long_form =
  let check = Syntax.since Stanza.syntax (2, 7) in
  let+ alias = field_o "alias" (check >>> Alias.decode)
  and+ mode = field "mode" ~default:Rule_mode.Standard (check >>> Rule_mode_decoder.decode)
  and+ enabled_if = Enabled_if.decode ~allowed_vars:Any ~since:(Some (2, 8)) ()
  and+ files = field "files" (check >>> files)
  and+ only_sources =
    field_o "only_sources" (Syntax.since Stanza.syntax (3, 14) >>> decode_only_sources)
  and+ syntax_version = Syntax.get_exn Stanza.syntax in
  let only_sources = Option.value only_sources ~default:Blang.false_ in
  { add_line_directive = false
  ; alias
  ; mode
  ; enabled_if
  ; files
  ; only_sources
  ; syntax_version
  }
;;

let decode =
  peek_exn
  >>= function
  | List (loc, Atom (_, A ("glob_files" as name)) :: _)
  | List (loc, Atom (_, A ("glob_files_rec" as name)) :: _) ->
    unsupported_dependency_glob ~loc name
  | List _ -> fields long_form
  | _ ->
    let+ files = String_with_vars.decode
    and+ syntax_version = Syntax.get_exn Stanza.syntax in
    { add_line_directive = false
    ; alias = None
    ; mode = Standard
    ; enabled_if = Blang.true_
    ; files
    ; only_sources = Blang.false_
    ; syntax_version
    }
;;
