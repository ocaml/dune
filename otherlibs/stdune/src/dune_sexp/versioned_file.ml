module First_line = Versioned_file_first_line

module type S = Versioned_file_intf.S

let parse_first_line (first_line : First_line.t) =
  let { First_line.lang = name_loc, name; version = ver_loc, ver } = first_line in
  let name = Syntax.Name.parse name in
  let ver_atom =
    match Atom.parse ver with
    | Some atom -> atom
    | None ->
      let has_non_ascii = String.exists ver ~f:(fun c -> Char.code c >= 128) in
      if has_non_ascii
      then User_error.raise ~loc:ver_loc [ Pp.text Atom.non_ascii_error_message ]
      else
        User_error.raise
          ~loc:ver_loc
          [ Pp.text "Invalid version. Version must be two numbers separated by a dot." ]
  in
  let dune_lang_ver =
    Decoder.parse Syntax.Version.decode Univ_map.empty (Atom (ver_loc, ver_atom))
  in
  (name_loc, name), (ver_loc, dune_lang_ver)
;;

let parse_ast ~syntax ~version ast decoder =
  let parsing_context = Univ_map.singleton (Syntax.key syntax) (Active version) in
  Decoder.parse (Decoder.enter decoder) parsing_context ast
;;

let parse_contents syntax lb ~f =
  let (name_loc, name), (ver_loc, version) = parse_first_line (First_line.lex lb) in
  let expected = Syntax.name syntax in
  if not (Syntax.Name.equal name expected)
  then (
    let name = Syntax.Name.to_string name in
    User_error.raise
      ~loc:name_loc
      [ Pp.textf "Unknown language %S." name ]
      ~hints:
        (User_message.did_you_mean name ~candidates:[ Syntax.Name.to_string expected ]));
  Syntax.check_supported ~dune_lang_ver:version syntax (ver_loc, version);
  let ast = Parser.parse lb ~mode:Many_as_one in
  parse_ast ~syntax ~version ast (f version)
;;

let load syntax fn ~f =
  Io.with_lexbuf_from_file_exn fn ~f:(fun lb ->
    Result.try_with (fun () -> parse_contents syntax lb ~f))
;;

let load_exn syntax fn ~f = Result.ok_exn (load syntax fn ~f)

module Make (Data : sig
    type t
  end) =
struct
  module Lang = struct
    type t =
      { syntax : Syntax.t
      ; data : Data.t
      }

    module Instance = struct
      type t =
        { syntax : Syntax.t
        ; data : Data.t
        ; version : Syntax.Version.t
        }
    end

    (* This mutable table is safe under the assumption that we call [register]
       only at the top level, which is currently true. *)
    let langs = Table.create (module Syntax.Name) 32

    let register syntax data =
      let name = Syntax.name syntax in
      if Table.mem langs name
      then
        Code_error.raise
          "Versioned_file.Lang.register: already registered"
          [ "name", Syntax.Name.to_dyn name ];
      Table.add_exn langs name { syntax; data }
    ;;

    let parse first_line : Instance.t =
      let (name_loc, name), (ver_loc, dune_lang_ver) = parse_first_line first_line in
      match Table.find langs name with
      | None ->
        let name = Syntax.Name.to_string name in
        User_error.raise
          ~loc:name_loc
          [ Pp.textf "Unknown language %S." name ]
          ~hints:
            (User_message.did_you_mean
               name
               ~candidates:(Table.keys langs |> List.map ~f:Syntax.Name.to_string))
      | Some t ->
        Syntax.check_supported ~dune_lang_ver t.syntax (ver_loc, dune_lang_ver);
        { syntax = t.syntax; data = t.data; version = dune_lang_ver }
    ;;

    (* TODO get_exn is only called with "dune" so far, but
       greatest_supported_version may return None for extensions which are not
       supported under the specified dune_lang version *)
    let get_exn name : Instance.t =
      let t = Table.find_exn langs name in
      { syntax = t.syntax
      ; data = t.data
      ; version = Syntax.greatest_supported_version_exn t.syntax
      }
    ;;
  end

  let parse_lang_exn lb =
    let first_line = First_line.lex lb in
    let lang = Lang.parse first_line in
    lang, Parser.parse lb ~mode:Many_as_one
  ;;

  let parse_ast ((lang : Lang.Instance.t), ast) ~f =
    parse_ast ~syntax:lang.syntax ~version:lang.version ast (f lang)
  ;;

  let parse_contents lb ~f =
    let ast = parse_lang_exn lb in
    parse_ast ast ~f
  ;;

  let load fn ~f =
    Io.with_lexbuf_from_file_exn fn ~f:(fun lb ->
      Result.try_with (fun () -> parse_contents lb ~f))
  ;;

  let load_exn fn ~f = Result.ok_exn (load fn ~f)
end

let no_more_lang =
  let open Decoder in
  let+ (_ : _ list) =
    multi_field
      "lang"
      (let+ loc = loc
       and+ _ = repeat raw in
       User_error.raise
         ~loc
         [ Pp.text "The (lang ..) line cannot appear more than once." ])
  in
  ()
;;
