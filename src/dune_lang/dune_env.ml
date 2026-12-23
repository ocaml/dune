open Import
open Decoder

let foreign_flags =
  let check = Syntax.since Stanza.syntax (1, 7) in
  let+ c = Ordered_set_lang.Unexpanded.field "c_flags" ~check
  and+ cxx = Ordered_set_lang.Unexpanded.field "cxx_flags" ~check in
  Foreign_language.Dict.make ~c ~cxx
;;

let menhir_flags ~since ~deleted_in =
  let decode =
    Syntax.since Menhir.syntax since
    >>> Syntax.deleted_in
          ~extra_info:"Use (menhir (flags ...)) instead."
          Menhir.syntax
          deleted_in
    >>> Ordered_set_lang.Unexpanded.decode
  in
  field_o "menhir_flags" decode
;;

module Inline_tests = struct
  type t =
    | Enabled
    | Disabled
    | Ignored

  let equal x y =
    match x, y with
    | Enabled, Enabled -> true
    | Disabled, Disabled -> true
    | Ignored, Ignored -> true
    | _, _ -> false
  ;;

  let hash = function
    | Enabled -> 0
    | Disabled -> 1
    | Ignored -> 2
  ;;

  let decode = enum [ "enabled", Enabled; "disabled", Disabled; "ignored", Ignored ]

  let to_string = function
    | Enabled -> "enabled"
    | Disabled -> "disabled"
    | Ignored -> "ignored"
  ;;
end

module Odoc = struct
  type warnings =
    | Fatal
    | Nonfatal

  type t = { warnings : warnings option }

  let empty = { warnings = None }

  let warnings_equal x y =
    match x, y with
    | Fatal, Fatal | Nonfatal, Nonfatal -> true
    | (Fatal | Nonfatal), _ -> false
  ;;

  let equal x y = Option.equal warnings_equal x.warnings y.warnings

  let hash { warnings } =
    Option.hash
      (function
        | Fatal -> 0
        | Nonfatal -> 1)
      warnings
  ;;

  let warnings_decode = enum [ "fatal", Fatal; "nonfatal", Nonfatal ]

  let decode =
    fields
    @@ let+ warnings = field_o "warnings" warnings_decode in
       { warnings }
  ;;
end

type config =
  { flags : Ocaml_flags.Spec.t
  ; foreign_flags : Ordered_set_lang.Unexpanded.t Foreign_language.Dict.t
  ; link_flags : Link_flags.Spec.t
  ; env_vars : Env.t
  ; binaries : File_binding.Unexpanded.t list option
  ; inline_tests : Inline_tests.t option
  ; menhir : Ordered_set_lang.Unexpanded.t Menhir_env.t
  ; odoc : Odoc.t
  ; js_of_ocaml : Ordered_set_lang.Unexpanded.t Js_of_ocaml.Env.t
  ; wasm_of_ocaml : Ordered_set_lang.Unexpanded.t Js_of_ocaml.Env.t
  ; rocq : Rocq_env.t
  ; format_config : Format_config.t option
  ; error_on_use : User_message.t option
  ; warn_on_load : User_message.t option
  ; bin_annot : bool option
  ; bin_annot_cms : bool option
  }

let dyn_of_config { bin_annot; bin_annot_cms; _ } =
  let open Dyn in
  record
    [ "bin_annot", option bool bin_annot; "bin_annot_cms", option bool bin_annot_cms ]
;;

let equal_config
      { flags
      ; foreign_flags
      ; link_flags
      ; env_vars
      ; binaries
      ; inline_tests
      ; menhir
      ; odoc
      ; js_of_ocaml
      ; wasm_of_ocaml
      ; rocq
      ; format_config
      ; error_on_use
      ; warn_on_load
      ; bin_annot
      ; bin_annot_cms
      }
      t
  =
  Ocaml_flags.Spec.equal flags t.flags
  && Foreign_language.Dict.equal
       Ordered_set_lang.Unexpanded.equal
       foreign_flags
       t.foreign_flags
  && Link_flags.Spec.equal link_flags t.link_flags
  && Env.equal env_vars t.env_vars
  && Option.equal (List.equal File_binding.Unexpanded.equal) binaries t.binaries
  && Option.equal Inline_tests.equal inline_tests t.inline_tests
  && Menhir_env.equal menhir t.menhir
  && Odoc.equal odoc t.odoc
  && Rocq_env.equal rocq t.rocq
  && Option.equal Format_config.equal format_config t.format_config
  && Js_of_ocaml.Env.equal js_of_ocaml t.js_of_ocaml
  && Js_of_ocaml.Env.equal wasm_of_ocaml t.wasm_of_ocaml
  && Option.equal User_message.equal error_on_use t.error_on_use
  && Option.equal User_message.equal warn_on_load t.warn_on_load
  && Option.equal Bool.equal bin_annot t.bin_annot
  && Option.equal Bool.equal bin_annot_cms t.bin_annot_cms
;;

let hash_ocaml_flags_spec { Ocaml_flags.Spec.flags = { common; specific }; melange } =
  let hash_osl = Ordered_set_lang.Unexpanded.hash in
  let { Lib_mode.Map.ocaml = { byte; native }; melange = melange_flags } = specific in
  let hash_melange = function
    | Ocaml_flags.Spec.Flags -> 0
    | Compile_flags -> 1
  in
  List.hash
    Int.hash
    [ hash_osl common
    ; hash_osl byte
    ; hash_osl native
    ; hash_osl melange_flags
    ; Option.hash hash_melange melange
    ]
;;

let hash_js_of_ocaml_env (env : Ordered_set_lang.Unexpanded.t Js_of_ocaml.Env.t) =
  let hash_osl = Ordered_set_lang.Unexpanded.hash in
  let { Js_of_ocaml.Flags.build_runtime; compile; link } = env.flags in
  Tuple.T3.hash hash_osl hash_osl hash_osl (build_runtime, compile, link)
;;

let hash_config
      { flags
      ; foreign_flags = { Foreign_language.Dict.c; cxx }
      ; link_flags
      ; env_vars
      ; binaries
      ; inline_tests
      ; menhir = { Menhir_env.flags = menhir_flags; explain }
      ; odoc
      ; js_of_ocaml
      ; wasm_of_ocaml
      ; rocq = _
      ; format_config
      ; error_on_use
      ; warn_on_load
      ; bin_annot
      ; bin_annot_cms
      }
  =
  let hash_osl = Ordered_set_lang.Unexpanded.hash in
  List.hash
    Int.hash
    [ hash_ocaml_flags_spec flags
    ; hash_osl c
    ; hash_osl cxx
    ; hash_osl link_flags
    ; Env.hash env_vars
    ; Option.hash List.length binaries
    ; Option.hash Inline_tests.hash inline_tests
    ; hash_osl menhir_flags
    ; Bool.hash (Option.is_some explain)
    ; Odoc.hash odoc
    ; hash_js_of_ocaml_env js_of_ocaml
    ; hash_js_of_ocaml_env wasm_of_ocaml
    ; Bool.hash (Option.is_some format_config)
    ; Bool.hash (Option.is_some error_on_use)
    ; Bool.hash (Option.is_some warn_on_load)
    ; Option.hash Bool.hash bin_annot
    ; Option.hash Bool.hash bin_annot_cms
    ]
;;

let empty_config =
  { flags = Ocaml_flags.Spec.standard
  ; foreign_flags = Foreign_language.Dict.make_both Ordered_set_lang.Unexpanded.standard
  ; link_flags = Link_flags.Spec.standard
  ; env_vars = Env.empty
  ; binaries = None
  ; inline_tests = None
  ; menhir = Menhir_env.empty
  ; odoc = Odoc.empty
  ; js_of_ocaml = Js_of_ocaml.Env.empty
  ; wasm_of_ocaml = Js_of_ocaml.Env.empty
  ; rocq = Rocq_env.default
  ; format_config = None
  ; error_on_use = None
  ; warn_on_load = None
  ; bin_annot = None
  ; bin_annot_cms = None
  }
;;

type pattern =
  | Profile of Profile.t
  | Any

let dyn_of_pattern =
  let open Dyn in
  function
  | Any -> variant "Any" []
  | Profile p -> variant "Profile" [ Profile.to_dyn p ]
;;

let equal_pattern x y =
  match x, y with
  | Profile x, Profile y -> Profile.equal x y
  | Any, Any -> true
  | _, _ -> false
;;

let hash_pattern = function
  | Any -> 0
  | Profile p -> Tuple.T2.hash Int.hash Profile.hash (1, p)
;;

type t =
  { loc : Loc.t
  ; rules : (pattern * config) list
  }

let hash { loc = _; rules } = List.hash (Tuple.T2.hash hash_pattern hash_config) rules

let to_dyn { rules; loc = _ } =
  let open Dyn in
  Dyn.list (pair dyn_of_pattern dyn_of_config) rules
;;

let equal { loc = _; rules } t =
  List.equal (Tuple.T2.equal equal_pattern equal_config) rules t.rules
;;

let inline_tests_field =
  field_o "inline_tests" (Syntax.since Stanza.syntax (1, 11) >>> Inline_tests.decode)
;;

let env_vars_decode =
  located (repeat (pair string string))
  >>| fun (loc, pairs) ->
  let pairs = List.map pairs ~f:(fun (var, value) -> Env.Var.of_string var, value) in
  match Env.Map.of_list pairs with
  | Ok vars -> Env.extend Env.empty ~vars
  | Error (k, _, _) ->
    User_error.raise
      ~loc
      [ Pp.textf "Variable %s is specified several times" (Env.Var.to_string k) ]
;;

let env_vars_field =
  fields_mutually_exclusive
    ~default:Env.empty
    [ "env-vars", Syntax.since Stanza.syntax (1, 5) >>> env_vars_decode
    ; "env_vars", Syntax.since Stanza.syntax (3, 24) >>> env_vars_decode
    ]
;;

let odoc_field =
  field "odoc" ~default:Odoc.empty (Syntax.since Stanza.syntax (2, 4) >>> Odoc.decode)
;;

let menhir_field ~since =
  field_o "menhir" (Syntax.since Menhir.syntax since >>> Menhir_env.decode)
;;

let js_of_ocaml_field =
  field
    "js_of_ocaml"
    ~default:Js_of_ocaml.Env.empty
    (Syntax.since Stanza.syntax (3, 0) >>> Js_of_ocaml.Env.decode ~mode:JS)
;;

let wasm_of_ocaml_field =
  field
    "wasm_of_ocaml"
    ~default:Js_of_ocaml.Env.empty
    (Syntax.since Stanza.syntax (3, 17) >>> Js_of_ocaml.Env.decode ~mode:Wasm)
;;

let bin_annot = field_o "bin_annot" (Syntax.since Stanza.syntax (3, 8) >>> bool)
let bin_annot_cms = field_o "bin_annot_cms" (Syntax.since Oxcaml.syntax (0, 1) >>> bool)

let config =
  let+ flags = Ocaml_flags.Spec.decode
  and+ foreign_flags = foreign_flags
  and+ link_flags =
    Link_flags.Spec.decode ~check:(Some (Syntax.since Stanza.syntax (3, 0)))
  and+ env_vars = env_vars_field
  and+ binaries =
    field_o
      "binaries"
      (Syntax.since Stanza.syntax (1, 6) >>> File_binding.Unexpanded.L.decode)
  and+ inline_tests = inline_tests_field
  and+ menhir = menhir_field ~since:Menhir.explain_since
  and+ menhir_flags = menhir_flags ~since:(2, 1) ~deleted_in:Menhir.explain_since
  and+ odoc = odoc_field
  and+ js_of_ocaml = js_of_ocaml_field
  and+ wasm_of_ocaml = wasm_of_ocaml_field
  and+ rocq = Rocq_env.decode
  and+ format_config = Format_config.field ~since:(2, 8)
  and+ bin_annot = bin_annot
  and+ bin_annot_cms = bin_annot_cms in
  let menhir =
    match menhir_flags, menhir with
    | Some flags, None -> { Menhir_env.empty with flags }
    | None, Some env -> env
    | None, None -> Menhir_env.empty
    | Some _, Some _ ->
      Code_error.raise "(menhir_flags) and (menhir) cannot both be present" []
  in
  { flags
  ; foreign_flags
  ; link_flags
  ; env_vars
  ; binaries
  ; inline_tests
  ; menhir
  ; odoc
  ; js_of_ocaml
  ; wasm_of_ocaml
  ; rocq
  ; format_config
  ; error_on_use = None
  ; warn_on_load = None
  ; bin_annot
  ; bin_annot_cms
  }
;;

let rule =
  enter
    (let+ pat =
       peek_exn
       >>= function
       | Atom (_, A "_") -> junk >>> return Any
       | _ ->
         let+ p = Profile.decode in
         Profile p
     and+ configs = fields config in
     pat, configs)
;;

let check_rules ~version ~loc rules =
  let rec has_after_any = function
    | [ (Any, _) ] | [] -> false
    | (Any, _) :: _ :: _ -> true
    | (Profile _, _) :: rules -> has_after_any rules
  in
  if has_after_any rules
  then (
    let is_error = version >= (3, 4) in
    User_warning.emit
      ~loc
      ~is_error
      [ Pp.text
          "This env stanza contains rules after a wildcard rule. These are going to be \
           ignored."
      ])
;;

let decode =
  let+ () = Syntax.since Stanza.syntax (1, 0)
  and+ loc = loc
  and+ rules = repeat rule
  and+ version = Syntax.get_exn Stanza.syntax in
  check_rules ~version ~loc rules;
  { loc; rules }
;;

let empty = { loc = Loc.none; rules = [] }

let find_opt t ~profile =
  List.find_map t.rules ~f:(fun (pat, cfg) ->
    match pat with
    | Any -> Some cfg
    | Profile a -> Option.some_if (a = profile) cfg)
;;

let find t ~profile = Option.value ~default:empty_config (find_opt t ~profile)
let map_configs t ~f = { t with rules = List.map t.rules ~f:(fun (p, c) -> p, f c) }

let add_error t ~message =
  map_configs t ~f:(fun c -> { c with error_on_use = Some message })
;;

let add_warning t ~message =
  map_configs t ~f:(fun c -> { c with warn_on_load = Some message })
;;

include Stanza.Make (struct
    type nonrec t = t

    include Poly
  end)
