open Stdune
open OpamParserTypes.FullPos
module Lexer = Opam_file_lexer
module OpamUrl = Dune_lang.Url
module Kind = Lexer.Kind

exception Parse_error of OpamParserTypes.FullPos.pos * string
exception Field_error of int * int * string

let parse_error (t : Lexer.t) msg =
  raise (Parse_error (Lexer.pos_of_offsets t t.start_pos t.stop_pos, msg))
;;

let[@inline] field_error (t : Lexer.t) msg =
  raise (Field_error (t.start_pos, t.stop_pos, msg))
;;

let not_fatal = function
  | Sys.Break | Assert_failure _ | Match_failure _ -> false
  | _ -> true
;;

let nopatch v =
  let s = OpamVersion.to_string (OpamVersion.nopatch (OpamVersion.of_string v)) in
  try Stdlib.Scanf.sscanf s "%u.%u%!" (fun maj min -> maj, min) with
  | Stdlib.Scanf.Scan_failure _ | Failure _ | End_of_file ->
    (try Stdlib.Scanf.sscanf s "%u%!" (fun maj -> maj, 0) with
     | Stdlib.Scanf.Scan_failure _ | Failure _ | End_of_file -> 0, 0)
;;

let[@inline] span_pos (t : Lexer.t) (a : pos) (b : pos) : pos =
  { filename = t.filename; start = a.start; stop = b.stop }
;;

let[@inline] start_lc (t : Lexer.t) =
  if t.null_pos then 0, 0 else Lexer.line_col_of_offset t t.start_pos
;;

let[@inline] pos_to_curr (t : Lexer.t) sl sc : pos =
  if t.null_pos
  then OpamTypesBase.pos_null
  else
    { filename = t.filename
    ; start = sl, sc
    ; stop = Lexer.line_col_of_offset t t.stop_pos
    }
;;

let[@inline] is_ident (k : Kind.t) =
  match k with
  | Ident | Ident_scoped -> true
  | _ -> false
;;

let[@inline] is_string (k : Kind.t) =
  match k with
  | String | String_triple | String_slow -> true
  | _ -> false
;;

let[@inline] is_relop (k : Kind.t) =
  match k with
  | Relop_eq | Relop_neq | Relop_geq | Relop_gt | Relop_leq | Relop_lt -> true
  | _ -> false
;;

let[@inline] is_envop (k : Kind.t) =
  match k with
  | Envop_pluseq | Envop_eqplus | Envop_eqpluseq | Envop_coloneq | Envop_eqcolon -> true
  | _ -> false
;;

let[@inline] is_value_cont (k : Kind.t) =
  match k with
  | Lbrace | And | Or -> true
  | _ -> false
;;

let[@inline] is_atom_value_cont (k : Kind.t) = is_value_cont k || is_relop k || is_envop k

let[@inline] relop_of_kind (k : Kind.t) : relop_kind =
  match k with
  | Relop_eq -> `Eq
  | Relop_neq -> `Neq
  | Relop_geq -> `Geq
  | Relop_gt -> `Gt
  | Relop_leq -> `Leq
  | Relop_lt -> `Lt
  | _ -> Code_error.raise "Opam_file_parser.relop_of_kind" []
;;

let[@inline] envop_of_kind (k : Kind.t) : env_update_op_kind =
  match k with
  | Envop_pluseq -> PlusEq
  | Envop_eqplus -> EqPlus
  | Envop_eqpluseq -> EqPlusEq
  | Envop_coloneq -> ColonEq
  | Envop_eqcolon -> EqColon
  | _ -> Code_error.raise "Opam_file_parser.envop_of_kind" []
;;

(* ========================================================================= *)
(* Layer 1: Syntax AST parser (OpamParserTypes.FullPos)                      *)
(* ========================================================================= *)

let[@inline] parse_atom_ast (t : Lexer.t) : value =
  let pos = Lexer.current_pos t in
  match t.kind with
  | Ident | Ident_scoped ->
    let s = Lexer.lexeme t in
    Lexer.next t;
    { pos; pelem = Ident s }
  | String | String_triple | String_slow ->
    let s = Lexer.str_val t in
    Lexer.next t;
    { pos; pelem = String s }
  | Int ->
    let n = t.int_val in
    Lexer.next t;
    { pos; pelem = Int n }
  | Bool_true ->
    Lexer.next t;
    { pos; pelem = Bool true }
  | Bool_false ->
    Lexer.next t;
    { pos; pelem = Bool false }
  | _ -> parse_error t "Parse error"
;;

let rec parse_value_ast (t : Lexer.t) : value = parse_or_tail t (parse_and_ast t)
and parse_and_ast (t : Lexer.t) : value = parse_and_tail t (parse_pfx_ast t)

and parse_or_tail (t : Lexer.t) (left : value) : value =
  let acc = ref left in
  while t.kind == Or do
    let op_pos = Lexer.current_pos t in
    Lexer.next t;
    let right = parse_and_ast t in
    acc
    := { pos = span_pos t !acc.pos right.pos
       ; pelem = Logop ({ pos = op_pos; pelem = `Or }, !acc, right)
       }
  done;
  !acc

and parse_and_tail (t : Lexer.t) (left : value) : value =
  let acc = ref left in
  while t.kind == And do
    let op_pos = Lexer.current_pos t in
    Lexer.next t;
    let right = parse_pfx_ast t in
    acc
    := { pos = span_pos t !acc.pos right.pos
       ; pelem = Logop ({ pos = op_pos; pelem = `And }, !acc, right)
       }
  done;
  !acc

and parse_pfx_ast (t : Lexer.t) : value =
  match t.kind with
  | Ident
  | Ident_scoped
  | String
  | String_triple
  | String_slow
  | Int
  | Bool_true
  | Bool_false -> parse_opt_tail t (parse_atom_rhs_ast t (parse_atom_ast t))
  | Relop_eq | Relop_neq | Relop_geq | Relop_gt | Relop_leq | Relop_lt ->
    let op_kind = relop_of_kind t.kind in
    let op_pos = Lexer.current_pos t in
    Lexer.next t;
    let a = parse_atom_ast t in
    parse_opt_tail
      t
      { pos = span_pos t op_pos a.pos
      ; pelem = Prefix_relop ({ pos = op_pos; pelem = op_kind }, a)
      }
  | (Lpar | Lbracket) as k ->
    let stop_kind : Kind.t = if k == Lpar then Rpar else Rbracket in
    let sl, sc = start_lc t in
    Lexer.next t;
    let vs = parse_values_ast t stop_kind in
    let p = pos_to_curr t sl sc in
    Lexer.next t;
    let pelem =
      if k == Lpar then Group { pos = p; pelem = vs } else List { pos = p; pelem = vs }
    in
    parse_opt_tail t { pos = p; pelem }
  | (Pfxop_not | Pfxop_defined) as k ->
    let op = if k == Pfxop_not then `Not else `Defined in
    let op_pos = Lexer.current_pos t in
    Lexer.next t;
    let v = parse_pfx_ast t in
    { pos = span_pos t op_pos v.pos; pelem = Pfxop ({ pos = op_pos; pelem = op }, v) }
  | _ -> parse_error t "Parse error"

and parse_opt_tail (t : Lexer.t) (v : value) : value =
  let acc = ref v in
  while t.kind == Lbrace do
    let lb_sl, lb_sc = start_lc t in
    Lexer.next t;
    let vs = parse_values_ast t Kind.Rbrace in
    let opts_pos = pos_to_curr t lb_sl lb_sc in
    Lexer.next t;
    acc
    := { pos = span_pos t !acc.pos opts_pos
       ; pelem = Option (!acc, { pos = opts_pos; pelem = vs })
       }
  done;
  !acc

and parse_atom_rhs_ast (t : Lexer.t) (a : value) : value =
  match t.kind with
  | Relop_eq | Relop_neq | Relop_geq | Relop_gt | Relop_leq | Relop_lt ->
    let op_kind = relop_of_kind t.kind in
    let op_pos = Lexer.current_pos t in
    Lexer.next t;
    let b = parse_atom_ast t in
    { pos = span_pos t a.pos b.pos
    ; pelem = Relop ({ pos = op_pos; pelem = op_kind }, a, b)
    }
  | Envop_pluseq | Envop_eqplus | Envop_eqpluseq | Envop_coloneq | Envop_eqcolon ->
    let op_kind = envop_of_kind t.kind in
    let op_pos = Lexer.current_pos t in
    Lexer.next t;
    let b = parse_atom_ast t in
    { pos = span_pos t a.pos b.pos
    ; pelem = Env_binding (a, { pos = op_pos; pelem = op_kind }, b)
    }
  | _ -> a

and[@tail_mod_cons] parse_values_ast (t : Lexer.t) (stop_kind : Kind.t) : value list =
  if t.kind == stop_kind
  then []
  else (
    let v = parse_value_ast t in
    v :: parse_values_ast t stop_kind)
;;

let rec parse_section_after_kind (t : Lexer.t) k k_pos section_name : opamfile_item =
  let lb_sl, lb_sc = start_lc t in
  Lexer.next t;
  let items = parse_items_ast t Kind.Rbrace in
  let items_pos = pos_to_curr t lb_sl lb_sc in
  Lexer.next t;
  { pos = span_pos t k_pos items_pos
  ; pelem =
      Section
        { section_kind = { pos = k_pos; pelem = k }
        ; section_name
        ; section_items = { pos = items_pos; pelem = items }
        }
  }

and parse_item_after_ident (t : Lexer.t) k k_pos : opamfile_item =
  match t.kind with
  | Colon ->
    Lexer.next t;
    let v = parse_value_ast t in
    { pos = span_pos t k_pos v.pos; pelem = Variable ({ pos = k_pos; pelem = k }, v) }
  | Lbrace -> parse_section_after_kind t k k_pos None
  | String | String_triple | String_slow ->
    let name = { pos = Lexer.current_pos t; pelem = Lexer.str_val t } in
    Lexer.next t;
    if t.kind <> Lbrace then parse_error t "Parse error";
    parse_section_after_kind t k k_pos (Some name)
  | _ -> parse_error t "Parse error"

and parse_item_ast (t : Lexer.t) : opamfile_item =
  if not (is_ident t.kind) then parse_error t "Parse error";
  let k_pos = Lexer.current_pos t in
  let k = Lexer.lexeme t in
  Lexer.next t;
  parse_item_after_ident t k k_pos

and[@tail_mod_cons] parse_items_ast (t : Lexer.t) (stop_kind : Kind.t)
  : opamfile_item list
  =
  if t.kind == stop_kind
  then []
  else (
    let item = parse_item_ast t in
    item :: parse_items_ast t stop_kind)
;;

let check_subsequent_opam_version ~format_2_1_or_greater items =
  List.iter items ~f:(function
    | { pelem = Variable ({ pelem = "opam-version"; _ }, { pelem = String ver; _ }); pos }
      ->
      if format_2_1_or_greater
      then raise (Parse_error (pos, "opam-version cannot be repeated"))
      else if nopatch ver > (2, 0)
      then raise (Parse_error (pos, "opam-version must be the first non-comment line"))
    | _ -> ())
;;

let mk_opam_ver (t : Lexer.t) k_pos v =
  { pos = span_pos t k_pos v.pos
  ; pelem = Variable ({ pos = k_pos; pelem = "opam-version" }, v)
  }
;;

let finish_opam_version_ast (t : Lexer.t) k_pos v0 =
  Lexer.next t;
  let v =
    v0 |> parse_atom_rhs_ast t |> parse_opt_tail t |> parse_and_tail t |> parse_or_tail t
  in
  let first = mk_opam_ver t k_pos v in
  first :: parse_items_ast t Eof
;;

let parse_ast_from_lexer (t : Lexer.t) : opamfile =
  Lexer.next t;
  let format_2_1_or_greater = ref false in
  let file_contents =
    match t.kind with
    | Eof -> []
    | (Ident | Ident_scoped) when String.equal (Lexer.lexeme t) "opam-version" ->
      let k_pos = Lexer.current_pos t in
      Lexer.next t;
      (match t.kind with
       | Colon ->
         Lexer.next t;
         (match t.kind with
          | String | String_triple | String_slow ->
            let ver = Lexer.str_val t in
            let v0 = { pos = Lexer.current_pos t; pelem = String ver } in
            let parsed_ver = nopatch ver in
            format_2_1_or_greater := parsed_ver >= (2, 1);
            if parsed_ver <= (2, 1)
            then finish_opam_version_ast t k_pos v0
            else (
              try finish_opam_version_ast t k_pos v0 with
              | e when not_fatal e ->
                let pos = Lexer.current_pos t in
                let sentinel =
                  { pos
                  ; pelem =
                      Section
                        { section_kind = { pos; pelem = "#" }
                        ; section_name = None
                        ; section_items = { pos; pelem = [] }
                        }
                  }
                in
                [ mk_opam_ver t k_pos v0; sentinel ])
          | _ ->
            let first = mk_opam_ver t k_pos (parse_value_ast t) in
            first :: parse_items_ast t Eof)
       | _ ->
         let first = parse_item_after_ident t "opam-version" k_pos in
         first :: parse_items_ast t Eof)
    | _ -> parse_items_ast t Eof
  in
  (match file_contents with
   | _ :: rest ->
     check_subsequent_opam_version ~format_2_1_or_greater:!format_2_1_or_greater rest
   | [] -> ());
  { file_contents; file_name = t.filename }
;;

let parse ~filename contents : opamfile =
  let t = Lexer.create ~filename contents in
  try parse_ast_from_lexer t with
  | Lexer.Error msg -> parse_error t msg
;;

let parse_value ~filename contents : value =
  let t = Lexer.create ~filename contents in
  try
    Lexer.next t;
    let v = parse_value_ast t in
    if t.kind <> Eof then parse_error t "Parse error";
    v
  with
  | Lexer.Error msg -> parse_error t msg
;;

(* ========================================================================= *)
(* Layer 2: Direct OpamFile.OPAM.t stream parser                             *)
(* ========================================================================= *)

let parse_value_null_pos (t : Lexer.t) =
  t.null_pos <- true;
  match parse_value_ast t with
  | v ->
    t.null_pos <- false;
    v
  | exception e ->
    t.null_pos <- false;
    raise e
;;

let skip_value (t : Lexer.t) = ignore (parse_value_null_pos t)

let skip_items (t : Lexer.t) (stop_kind : Kind.t) =
  t.null_pos <- true;
  match parse_items_ast t stop_kind with
  | _ -> t.null_pos <- false
  | exception e ->
    t.null_pos <- false;
    raise e
;;

let lower_hex_set =
  Bytes.Ascii_set.of_predicate (function
    | '0' .. '9' | 'a' .. 'f' -> true
    | _ -> false)
;;

let pkg_name_set =
  Bytes.Ascii_set.of_predicate (function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '+' -> true
    | _ -> false)
;;

let ver_char_set =
  Bytes.Ascii_set.of_predicate (function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '+' | '.' | '~' -> true
    | _ -> false)
;;

let[@inline] filter_of_ident_slice (t : Lexer.t) : OpamTypes.filter =
  let s = Lexer.lexeme t in
  if t.kind == Ident
  then OpamTypes.FIdent ([], OpamVariable.of_string s, None)
  else (
    try OpamTypes.FIdent (OpamTypesBase.filter_ident_of_string s) with
    | Failure msg -> field_error t msg)
;;

(* Fast URL parser avoiding Re regexes and intermediate string allocation *)
let[@inline] bytes_starts_with (buf : bytes) off len (prefix : string) =
  let plen = String.length prefix in
  len >= plen && Bytes.equal_string_unchecked buf ~pos:off ~len:plen prefix
;;

let[@inline] mk_url_slice
               backend
               ~transport
               ~default_backend
               (buf : bytes)
               off
               len
               prefix_len
  : OpamUrl.t
  =
  let p_off = off + prefix_len in
  let p_len = len - prefix_len in
  let hi = Bytes.index_in_range_unchecked buf ~pos:p_off ~len:p_len '#' in
  let path =
    Bytes.sub_string_unchecked buf ~pos:p_off ~len:(if hi < 0 then p_len else hi - p_off)
  in
  let hash =
    if hi < 0 || hi + 1 >= off + len
    then None
    else Some (Bytes.sub_string_unchecked buf ~pos:(hi + 1) ~len:(off + len - hi - 1))
  in
  { OpamUrl.transport
  ; path
  ; hash
  ; backend = Option.value backend ~default:default_backend
  }
;;

let[@inline never] parse_url_slow backend (t : Lexer.t) (buf : bytes) off len : OpamUrl.t =
  let s = Bytes.sub_string_unchecked buf ~pos:off ~len in
  try
    match backend with
    | None -> OpamUrl.parse ~handle_suffix:false ~from_file:true s
    | Some b -> OpamUrl.parse ~backend:b ~handle_suffix:false s
  with
  | Failure msg | Invalid_argument msg | OpamUrl.Parse_error msg -> field_error t msg
;;

let parse_url_slice backend (t : Lexer.t) (buf : bytes) off len : OpamUrl.t =
  let c0 = if len >= 7 then Bytes.unsafe_get buf off else '\000' in
  if c0 = 'h'
  then
    if bytes_starts_with buf off len "https://"
    then mk_url_slice backend ~transport:"https" ~default_backend:`http buf off len 8
    else if bytes_starts_with buf off len "http://"
    then mk_url_slice backend ~transport:"http" ~default_backend:`http buf off len 7
    else parse_url_slow backend t buf off len
  else if c0 = 'g' && len >= 10
  then
    if bytes_starts_with buf off len "git+https://"
    then mk_url_slice backend ~transport:"https" ~default_backend:`git buf off len 12
    else if bytes_starts_with buf off len "git+http://"
    then mk_url_slice backend ~transport:"http" ~default_backend:`git buf off len 11
    else if bytes_starts_with buf off len "git+ssh://"
    then mk_url_slice backend ~transport:"ssh" ~default_backend:`git buf off len 10
    else if bytes_starts_with buf off len "git+file://"
    then mk_url_slice backend ~transport:"file" ~default_backend:`git buf off len 11
    else parse_url_slow backend t buf off len
  else parse_url_slow backend t buf off len
;;

let parse_url_tok backend (t : Lexer.t) : OpamUrl.t =
  let u =
    match t.kind with
    | String ->
      parse_url_slice backend t t.raw_buf (t.start_pos + 1) (t.stop_pos - t.start_pos - 2)
    | String_triple | String_slow ->
      let s = Lexer.str_val t in
      parse_url_slice backend t (Bytes.unsafe_of_string s) 0 (String.length s)
    | _ -> field_error t "expected string"
  in
  Lexer.next t;
  if is_atom_value_cont t.kind then field_error t "expected string";
  u
;;

let[@inline never] parse_hash_fallback (t : Lexer.t) (buf : bytes) off len =
  match Checksum.of_string_opt (Bytes.sub_string_unchecked buf ~pos:off ~len) with
  | Some h -> h
  | None -> field_error t "invalid checksum"
;;

let parse_hash_slice (t : Lexer.t) (buf : bytes) off len =
  match
    if len = 71 && bytes_starts_with buf off 71 "sha256="
    then Some (`SHA256, 7)
    else if len = 135 && bytes_starts_with buf off 135 "sha512="
    then Some (`SHA512, 7)
    else if len = 36 && bytes_starts_with buf off 36 "md5="
    then Some (`MD5, 4)
    else if len = 32
    then Some (`MD5, 0)
    else None
  with
  | None -> parse_hash_fallback t buf off len
  | Some (kind, plen) ->
    let s =
      Bytes.sub_string_if_ascii_set_unchecked
        buf
        ~pos:(off + plen)
        ~len:(len - plen)
        lower_hex_set
    in
    if String.length s <> 0
    then Checksum.unsafe_of_lowercase_hex kind s
    else parse_hash_fallback t buf off len
;;

let parse_hash_tok (t : Lexer.t) =
  let h =
    match t.kind with
    | String ->
      parse_hash_slice t t.raw_buf (t.start_pos + 1) (t.stop_pos - t.start_pos - 2)
    | String_triple | String_slow ->
      let s = Lexer.str_val t in
      parse_hash_slice t (Bytes.unsafe_of_string s) 0 (String.length s)
    | _ -> field_error t "expected string"
  in
  Lexer.next t;
  if is_atom_value_cont t.kind then field_error t "expected string";
  h
;;

let[@inline never] validate_ext_version_slow (t : Lexer.t) s =
  if String.is_empty s then field_error t "Package version can't be empty";
  (try
     let expanded =
       if String.contains s '%'
       then OpamFilter.expand_string (fun _ -> Some (OpamTypes.S "-")) s
       else s
     in
     ignore (OpamPackage.Version.of_string expanded)
   with
   | Failure msg -> field_error t (Printf.sprintf "Invalid version string %S: %s" s msg));
  OpamTypes.FString s
;;

let[@inline] expect_string (t : Lexer.t) =
  if not (is_string t.kind) then field_error t "expected string";
  let s = Lexer.str_val t in
  Lexer.next t;
  if is_atom_value_cont t.kind then field_error t "expected string";
  s
;;

let[@inline] expect_stripped_string (t : Lexer.t) =
  let s =
    match t.kind with
    | String ->
      Bytes.trim_sub_string_unchecked
        t.raw_buf
        ~pos:(t.start_pos + 1)
        ~len:(t.stop_pos - t.start_pos - 2)
    | String_triple ->
      Bytes.trim_sub_string_unchecked
        t.raw_buf
        ~pos:(t.start_pos + 3)
        ~len:(t.stop_pos - t.start_pos - 6)
    | String_slow ->
      let s = t.str in
      let len = String.length s in
      if len = 0 || (s.[0] > ' ' && s.[len - 1] > ' ')
      then s
      else Bytes.trim_sub_string_unchecked (Bytes.unsafe_of_string s) ~pos:0 ~len
    | _ -> field_error t "expected string"
  in
  Lexer.next t;
  if is_atom_value_cont t.kind then field_error t "expected string";
  s
;;

let[@inline never] parse_pkg_name_slow (t : Lexer.t) s =
  try OpamPackage.Name.of_string s with
  | Failure msg -> field_error t msg
;;

let[@inline] parse_pkg_name_current (t : Lexer.t) =
  match t.kind with
  | String ->
    let buf = t.raw_buf in
    let off = t.start_pos + 1 in
    let len = t.stop_pos - t.start_pos - 2 in
    if
      len > 0
      &&
      let c0 = Bytes.unsafe_get buf off in
      (c0 >= 'a' && c0 <= 'z') || (c0 >= 'A' && c0 <= 'Z')
    then (
      let s = Bytes.sub_string_if_ascii_set_unchecked buf ~pos:off ~len pkg_name_set in
      if String.length s <> 0
      then OpamPackage.Name.unsafe_of_string s
      else parse_pkg_name_slow t (Bytes.sub_string_unchecked buf ~pos:off ~len))
    else
      parse_pkg_name_slow
        t
        (if len = 0 then "" else Bytes.sub_string_unchecked buf ~pos:off ~len)
  | String_triple | String_slow -> parse_pkg_name_slow t (Lexer.str_val t)
  | _ -> field_error t "expected string"
;;

(* Filter parsing directly from token stream *)
let filter_of_atom (t : Lexer.t) : OpamTypes.filter =
  match t.kind with
  | Bool_true ->
    Lexer.next t;
    FBool true
  | Bool_false ->
    Lexer.next t;
    FBool false
  | String | String_triple | String_slow ->
    let f = OpamTypes.FString (Lexer.str_val t) in
    Lexer.next t;
    f
  | Int ->
    let n = t.int_val in
    Lexer.next t;
    FString (Int.to_string n)
  | Ident | Ident_scoped ->
    let f = filter_of_ident_slice t in
    Lexer.next t;
    f
  | _ -> field_error t "expected filter-expression"
;;

let[@inline] parse_filter_atom_or_relop (t : Lexer.t) msg : OpamTypes.filter =
  let a = filter_of_atom t in
  if is_relop t.kind
  then (
    let op = relop_of_kind t.kind in
    Lexer.next t;
    FOp (a, op, filter_of_atom t))
  else if is_envop t.kind
  then field_error t msg
  else a
;;

let rec parse_filter_expr (t : Lexer.t) : OpamTypes.filter =
  let acc = ref (parse_filter_and t) in
  while t.kind == Or do
    Lexer.next t;
    acc := OpamTypes.FOr (!acc, parse_filter_and t)
  done;
  !acc

and parse_filter_and (t : Lexer.t) : OpamTypes.filter =
  let acc = ref (parse_filter_pfx t) in
  while t.kind == And do
    Lexer.next t;
    acc := OpamTypes.FAnd (!acc, parse_filter_pfx t)
  done;
  !acc

and parse_filter_pfx (t : Lexer.t) : OpamTypes.filter =
  match t.kind with
  | Pfxop_not ->
    Lexer.next t;
    FNot (parse_filter_pfx t)
  | Pfxop_defined ->
    Lexer.next t;
    FDefined (parse_filter_pfx t)
  | _ ->
    let f =
      match t.kind with
      | Ident
      | Ident_scoped
      | String
      | String_triple
      | String_slow
      | Int
      | Bool_true
      | Bool_false -> parse_filter_atom_or_relop t "expected filter-expression"
      | Lpar ->
        Lexer.next t;
        let f = parse_single_filter t Kind.Rpar in
        Lexer.next t;
        f
      | _ -> field_error t "expected filter-expression"
    in
    if t.kind == Lbrace then field_error t "expected filter-expression";
    f

and parse_single_filter (t : Lexer.t) (stop_kind : Kind.t) : OpamTypes.filter =
  let f = parse_filter_expr t in
  if t.kind <> stop_kind then field_error t "expected a single filter expression";
  f
;;

let parse_opt_filter_brace (t : Lexer.t) : OpamTypes.filter option =
  let res =
    if t.kind == Lbrace
    then (
      Lexer.next t;
      let f = if t.kind == Rbrace then None else Some (parse_single_filter t Rbrace) in
      Lexer.next t;
      f)
    else None
  in
  if is_value_cont t.kind then field_error t "unexpected continuation";
  res
;;

(* Filtered constraints for depends/depopts/conflicts *)
let negate_filtered_constraint = function
  | OpamTypes.Constraint (op, v) -> OpamTypes.Constraint (OpamFormula.neg_relop op, v)
  | Filter f -> Filter (FNot f)
;;

let[@inline] parse_version_expr_current (t : Lexer.t) : OpamTypes.filter =
  match t.kind with
  | String ->
    let off = t.start_pos + 1 in
    let len = t.stop_pos - t.start_pos - 2 in
    let s =
      Bytes.sub_string_if_ascii_set_unchecked t.raw_buf ~pos:off ~len ver_char_set
    in
    if String.length s <> 0
    then OpamTypes.FString s
    else
      validate_ext_version_slow
        t
        (if len = 0 then "" else Bytes.sub_string_unchecked t.raw_buf ~pos:off ~len)
  | String_triple | String_slow -> validate_ext_version_slow t (Lexer.str_val t)
  | Ident | Ident_scoped -> filter_of_ident_slice t
  | _ -> field_error t "expected version-expr"
;;

let rec parse_filtered_constraints (t : Lexer.t) (stop_kind : Kind.t) =
  if t.kind == stop_kind
  then OpamFormula.Empty
  else (
    let acc = ref (parse_fc_or t) in
    while t.kind != stop_kind do
      acc := OpamFormula.And (!acc, parse_fc_or t)
    done;
    !acc)

and parse_fc_or (t : Lexer.t) =
  let acc = ref (parse_fc_and t) in
  while t.kind == Or do
    Lexer.next t;
    acc := OpamFormula.Or (!acc, parse_fc_and t)
  done;
  !acc

and parse_fc_and (t : Lexer.t) =
  let acc = ref (parse_fc_pfx t) in
  while t.kind == And do
    Lexer.next t;
    acc := OpamFormula.And (!acc, parse_fc_pfx t)
  done;
  !acc

and parse_fc_pfx (t : Lexer.t) : OpamTypes.condition =
  match t.kind with
  | Pfxop_not ->
    Lexer.next t;
    OpamFormula.neg negate_filtered_constraint (parse_fc_pfx t)
  | Pfxop_defined ->
    Lexer.next t;
    Atom (Filter (FDefined (parse_filter_pfx t)))
  | _ ->
    let c : OpamTypes.condition =
      match t.kind with
      | Relop_eq | Relop_neq | Relop_geq | Relop_gt | Relop_leq | Relop_lt ->
        let op = relop_of_kind t.kind in
        Lexer.next t;
        let v = parse_version_expr_current t in
        Lexer.next t;
        Atom (Constraint (op, v))
      | Lpar ->
        Lexer.next t;
        let inner = parse_filtered_constraints t Rpar in
        Lexer.next t;
        Block inner
      | Ident
      | Ident_scoped
      | String
      | String_triple
      | String_slow
      | Int
      | Bool_true
      | Bool_false ->
        Atom (Filter (parse_filter_atom_or_relop t "expected filtered-constraint"))
      | _ -> field_error t "expected filtered-constraint"
    in
    if t.kind == Lbrace then field_error t "unexpected option in constraint";
    c
;;

(* Package formula parsing directly into OpamTypes.filtered_formula *)
let rec parse_pkg_formula_items ~conj (t : Lexer.t) (stop_kind : Kind.t) =
  if t.kind == stop_kind
  then OpamFormula.Empty
  else (
    let acc = ref (parse_pkg_or ~conj t) in
    while t.kind != stop_kind do
      let item = parse_pkg_or ~conj t in
      acc := if conj then OpamFormula.And (!acc, item) else OpamFormula.Or (!acc, item)
    done;
    !acc)

and parse_pkg_or ~conj (t : Lexer.t) =
  let acc = ref (parse_pkg_and ~conj t) in
  while t.kind == Or do
    Lexer.next t;
    acc := OpamFormula.Or (!acc, parse_pkg_and ~conj t)
  done;
  !acc

and parse_pkg_and ~conj (t : Lexer.t) =
  let acc = ref (parse_pkg_primary ~conj t) in
  while t.kind == And do
    Lexer.next t;
    acc := OpamFormula.And (!acc, parse_pkg_primary ~conj t)
  done;
  !acc

and parse_pkg_primary ~conj (t : Lexer.t) : OpamTypes.filtered_formula =
  match t.kind with
  | String | String_triple | String_slow ->
    let name = parse_pkg_name_current t in
    Lexer.next t;
    let cond =
      if t.kind == Lbrace
      then (
        Lexer.next t;
        let c = parse_filtered_constraints t Rbrace in
        Lexer.next t;
        if t.kind == Lbrace then field_error t "unexpected option in pkg-formula";
        c)
      else if is_relop t.kind || is_envop t.kind
      then field_error t "expected pkg-name"
      else OpamFormula.Empty
    in
    OpamFormula.Atom (name, cond)
  | Lpar ->
    Lexer.next t;
    let inner = parse_pkg_formula_items ~conj t Rpar in
    Lexer.next t;
    if t.kind == Lbrace then field_error t "unexpected option on group in pkg-formula";
    OpamFormula.Block inner
  | _ -> field_error t "expected pkg-formula"
;;

let parse_pkg_formula ~conj (t : Lexer.t) =
  let f =
    if t.kind == Lbracket
    then (
      Lexer.next t;
      let f = parse_pkg_formula_items ~conj t Rbracket in
      Lexer.next t;
      f)
    else parse_pkg_or ~conj t
  in
  if is_value_cont t.kind then field_error t "unexpected continuation";
  f
;;

(* Depth-1 list helper *)
let[@tail_mod_cons] rec parse_list_loop (t : Lexer.t) parse_elem =
  if t.kind == Rbracket
  then []
  else (
    let x = parse_elem t in
    x :: parse_list_loop t parse_elem)
;;

let[@inline] parse_list_depth1 (t : Lexer.t) parse_elem =
  if t.kind == Lbracket
  then (
    Lexer.next t;
    let res = parse_list_loop t parse_elem in
    Lexer.next t;
    if is_value_cont t.kind then field_error t "unexpected continuation";
    res)
  else [ parse_elem t ]
;;

let parse_url_elem t = parse_url_tok None t

(* Command parsing *)
let parse_arg (t : Lexer.t) : OpamTypes.arg =
  let simple : OpamTypes.simple_arg =
    match t.kind with
    | String | String_triple | String_slow -> OpamTypes.CString (Lexer.str_val t)
    | Ident | Ident_scoped -> OpamTypes.CIdent (Lexer.lexeme t)
    | _ -> field_error t "expected ident-or-string"
  in
  Lexer.next t;
  if is_relop t.kind || is_envop t.kind then field_error t "expected ident-or-string";
  simple, parse_opt_filter_brace t
;;

let parse_command_list_inner (t : Lexer.t) : OpamTypes.command =
  let args = parse_list_loop t parse_arg in
  Lexer.next t;
  args, parse_opt_filter_brace t
;;

let parse_command_elem (t : Lexer.t) =
  if t.kind <> Lbracket then field_error t "expected command";
  Lexer.next t;
  parse_command_list_inner t
;;

let parse_commands (t : Lexer.t) : OpamTypes.command list =
  if t.kind == Lbracket
  then (
    Lexer.next t;
    if t.kind == Lbracket
    then (
      let res = parse_list_loop t parse_command_elem in
      Lexer.next t;
      if is_value_cont t.kind then field_error t "unexpected continuation";
      res)
    else [ parse_command_list_inner t ])
  else [ [ parse_arg t ], None ]
;;

(* Shared helpers for URL sections and top-level OPAM sections/fields *)
let[@inline] mk_err (t : Lexer.t) field spos epos msg =
  field, (Some (Lexer.pos_of_offsets t spos epos), msg)
;;

let parse_section_header (t : Lexer.t) =
  let name =
    if is_string t.kind
    then (
      let s = Lexer.str_val t in
      Lexer.next t;
      if t.kind <> Lbrace then parse_error t "Parse error";
      Some s)
    else None
  in
  Lexer.next t;
  name
;;

let skip_bad_field (t : Lexer.t) ~is_unknown ~k ~item_start =
  skip_value t;
  let prefix = if is_unknown then "Invalid field " else "Duplicate field " in
  mk_err t k item_start t.stop_pos (prefix ^ k)
;;

let skip_section_err (t : Lexer.t) name item_start msg =
  skip_items t Rbrace;
  let stop = t.stop_pos in
  Lexer.next t;
  mk_err t name item_start stop msg
;;

(* URL section parser *)
let url_key_names =
  Array.of_list
    (String.split_on_char
       ~sep:' '
       "src archive http git darcs hg local checksum mirrors subpath")
;;

let url_key_table = Bytes.Keyword_table.create url_key_names

let url_backend_of_key = function
  | 1 | 2 -> Some `http
  | 3 -> Some `git
  | 4 -> Some `darcs
  | 5 -> Some `hg
  | 6 -> Some `rsync
  | _ -> None
;;

let parse_url_section (t : Lexer.t) ~sec_start =
  let seen = ref 0 in
  let chosen_url = ref None in
  let chosen_prio = ref 7 in
  let checksum = ref [] in
  let mirrors = ref [] in
  let subpath = ref None in
  let url_errors = ref [] in
  let cur_key_id = ref 0 in
  let cur_val_start = ref 0 in
  let buf = t.raw_buf in
  while t.kind != Rbrace do
    try
      while t.kind != Rbrace do
        if not (is_ident t.kind) then parse_error t "Parse error";
        let item_start = t.start_pos in
        let item_len = t.stop_pos - item_start in
        let key_id =
          Bytes.Keyword_table.find_unchecked
            url_key_table
            buf
            ~pos:item_start
            ~len:item_len
        in
        Lexer.next t;
        if t.kind == Colon
        then (
          let val_start = t.stop_pos in
          Lexer.next t;
          if key_id < 0 || !seen land (1 lsl key_id) <> 0
          then (
            let k =
              if key_id < 0
              then Bytes.sub_string_unchecked buf ~pos:item_start ~len:item_len
              else Array.unsafe_get url_key_names key_id
            in
            url_errors
            := skip_bad_field t ~is_unknown:(key_id < 0) ~k ~item_start :: !url_errors)
          else (
            seen := !seen lor (1 lsl key_id);
            cur_key_id := key_id;
            cur_val_start := val_start;
            if key_id <= 6
            then (
              let u = parse_url_tok (url_backend_of_key key_id) t in
              let dup_id =
                if key_id < !chosen_prio
                then (
                  let prev = !chosen_prio in
                  chosen_url := Some u;
                  chosen_prio := key_id;
                  prev)
                else key_id
              in
              if dup_id < 7
              then
                url_errors
                := mk_err
                     t
                     (Array.unsafe_get url_key_names dup_id)
                     sec_start
                     t.stop_pos
                     "Too many URLS"
                   :: !url_errors)
            else if key_id = 7
            then checksum := parse_list_depth1 t parse_hash_tok
            else if key_id = 8
            then mirrors := parse_list_depth1 t parse_url_elem
            else (
              let s = expect_string t in
              try subpath := Some (OpamFilename.SubPath.of_string s) with
              | Failure msg | Invalid_argument msg -> field_error t msg)))
        else (
          match t.kind with
          | Lbrace | String | String_triple | String_slow ->
            let k = Bytes.sub_string_unchecked buf ~pos:item_start ~len:item_len in
            ignore (parse_section_header t);
            url_errors
            := skip_section_err t k item_start ("Invalid section " ^ k) :: !url_errors
          | _ -> parse_error t "Parse error")
      done
    with
    | Field_error (spos, epos, msg) ->
      Lexer.rewind t !cur_val_start;
      skip_value t;
      url_errors
      := mk_err t (Array.unsafe_get url_key_names !cur_key_id) spos epos msg
         :: !url_errors
  done;
  let sec_stop = t.stop_pos in
  Lexer.next t;
  match !chosen_url with
  | None -> Error sec_stop
  | Some u ->
    Ok
      ( OpamFile.URL.make ~mirrors:!mirrors ~checksum:!checksum ~subpath:!subpath u
      , !url_errors )
;;

(* Top-level key classifier: 0..41 known fields, 42=opam-version, 43=url,
   44=extra-source, 45=x-ext, -1=unknown *)
let top_key_names =
  Array.of_list
    (String.split_on_char
       ~sep:' '
       "name version synopsis description maintainer authors author license tags \
        homepage doc bug-reports depends depopts conflicts conflict-class available \
        flags setenv build run-test install remove substs patches build-env features \
        messages post-messages depexts libraries syntax dev-repo pin-depends extra-files \
        configure-style ocaml-version os descr extra-sources build-test build-doc \
        opam-version url extra-source")
;;

let top_key_table = Bytes.Keyword_table.create top_key_names

let[@inline] classify_top_key (buf : bytes) off len =
  if len >= 2 && Bytes.unsafe_get buf off = 'x' && Bytes.unsafe_get buf (off + 1) = '-'
  then 45
  else Bytes.Keyword_table.find_unchecked top_key_table buf ~pos:off ~len
;;

let validate_opam_version ?(optional = false) ~format_version ~pos v =
  let ok =
    match v with
    | Some v ->
      v == format_version
      || OpamVersion.compare format_version (OpamVersion.nopatch v) >= 0
    | None -> optional
  in
  if not ok
  then
    OpamPp.bad_version
      ~pos
      "unsupported or missing file format version; should be %s or older"
      (OpamVersion.to_string format_version)
;;

(* AST helpers for rare/deprecated OPAM fields *)
let ast_unwrap_list_depth expected_depth (v : value) =
  let rec depth (v : value) =
    match v.pelem with
    | List { pelem = []; _ } -> 1
    | List { pelem = x :: _; _ } -> 1 + depth x
    | Option (x, _) -> depth x
    | _ -> 0
  in
  let rec wrap n (v : value) : value =
    if n <= 0
    then v
    else
      wrap
        (n - 1)
        { pos = OpamTypesBase.pos_null
        ; pelem = List { pos = OpamTypesBase.pos_null; pelem = [ v ] }
        }
  in
  wrap (expected_depth - depth v) v
;;

let ast_list_items (v : value) =
  match v.pelem with
  | List { pelem = l; _ } -> l
  | _ -> [ v ]
;;

let ast_map_list ?(depth = 0) (t : Lexer.t) f (v : value) =
  match (ast_unwrap_list_depth depth v).pelem with
  | List { pelem = l; _ } -> List.map l ~f
  | _ -> field_error t "expected list"
;;

let ast_string (t : Lexer.t) (v : value) =
  match v.pelem with
  | String s -> s
  | _ -> field_error t "expected string"
;;

let ast_string_tr t v = String.trim (ast_string t v)

let ast_ident (t : Lexer.t) (v : value) =
  match v.pelem with
  | Ident s -> s
  | _ -> field_error t "expected ident"
;;

let ast_option_pair (v : value) =
  match v.pelem with
  | Option (a, { pelem = l; _ }) -> a, l
  | _ -> v, []
;;

let ast_pair (t : Lexer.t) fa fb (v : value) =
  match v.pelem with
  | List { pelem = [ a; b ]; _ } -> fa a, fb b
  | _ -> field_error t "expected pair"
;;

let ast_try (t : Lexer.t) f x =
  try f x with
  | Failure msg | Invalid_argument msg | OpamUrl.Parse_error msg -> field_error t msg
;;

let ast_pkgname t v = ast_try t OpamPackage.Name.of_string (ast_string t v)
let ast_basename t v = ast_try t OpamFilename.Base.of_string (ast_string t v)
let ast_url t v = ast_try t OpamUrl.of_string (ast_string t v)

let ast_hash t v =
  match Checksum.of_string_opt (ast_string t v) with
  | Some h -> h
  | None -> field_error t "invalid checksum"
;;

let ast_filter (t : Lexer.t) (l : value list) : OpamTypes.filter =
  let rec aux (v : value) : OpamTypes.filter =
    match v.pelem with
    | Bool b -> FBool b
    | String s -> FString s
    | Int i -> FString (Int.to_string i)
    | Ident s -> FIdent (ast_try t OpamTypesBase.filter_ident_of_string s)
    | Group { pelem = g; _ } -> parse_list g
    | Relop (op, a, b) -> FOp (aux a, op.pelem, aux b)
    | Pfxop ({ pelem = `Not; _ }, e) -> FNot (aux e)
    | Pfxop ({ pelem = `Defined; _ }, e) -> FDefined (aux e)
    | Logop ({ pelem = `And; _ }, a, b) -> FAnd (aux a, aux b)
    | Logop ({ pelem = `Or; _ }, a, b) -> FOr (aux a, aux b)
    | _ -> field_error t "expected filter-expression"
  and parse_list = function
    | [] -> FBool true
    | [ { pelem = Group { pelem = [ f ]; _ }; _ } ] | [ f ] -> aux f
    | _ -> field_error t "expected a single filter expression"
  in
  parse_list l
;;

let ast_opt_filter t = function
  | [] -> None
  | l -> Some (ast_filter t l)
;;

let ast_env_binding (t : Lexer.t) (v : value) : OpamTypes.env_update =
  match ast_list_items v with
  | [ { pelem = Relop ({ pelem = `Eq; _ }, { pelem = Ident i; _ }, { pelem = String s; _ })
      ; _
      }
    ] -> i, OpamParserTypes.Eq, s, None
  | [ { pelem = Env_binding ({ pelem = Ident i; _ }, op, { pelem = String s; _ }); _ } ]
    -> i, op.pelem, s, None
  | _ -> field_error t "expected env-binding"
;;

let ast_filtered_constraints (t : Lexer.t) (l : value list) : OpamTypes.condition =
  let ast_ext_version (v : value) : OpamTypes.filter =
    match v.pelem with
    | String s ->
      let _ =
        ast_try
          t
          OpamPackage.Version.of_string
          (OpamFilter.expand_string (fun _ -> Some (S "-")) s)
      in
      FString s
    | Ident s -> FIdent (ast_try t OpamTypesBase.filter_ident_of_string s)
    | _ -> field_error t "expected version-expr"
  in
  let rec parse_list l =
    let rec aux (v : value) : OpamTypes.condition =
      match v.pelem with
      | Prefix_relop (op, v) -> Atom (Constraint (op.pelem, ast_ext_version v))
      | Logop ({ pelem = `And; _ }, a, b) -> And (aux a, aux b)
      | Logop ({ pelem = `Or; _ }, a, b) -> Or (aux a, aux b)
      | Pfxop ({ pelem = `Not; _ }, v) ->
        OpamFormula.neg negate_filtered_constraint (aux v)
      | Group { pelem = g; _ } -> Block (parse_list g)
      | Bool _ | String _ | Int _ | Ident _ | Relop _ | Pfxop ({ pelem = `Defined; _ }, _)
        -> Atom (Filter (ast_filter t [ v ]))
      | _ -> field_error t "expected filtered-constraint"
    in
    OpamFormula.ands (List.map l ~f:aux)
  in
  parse_list l
;;

let ast_pkg_formula_items (t : Lexer.t) (l : value list) : OpamTypes.filtered_formula =
  let rec parse_list l =
    let rec aux (v : value) : OpamTypes.filtered_formula =
      match v.pelem with
      | String _ | Option _ ->
        let a, cs = ast_option_pair v in
        Atom (ast_pkgname t a, ast_filtered_constraints t cs)
      | Group { pelem = g; _ } -> Block (parse_list g)
      | Logop ({ pelem = `Or; _ }, a, b) -> Or (aux a, aux b)
      | Logop ({ pelem = `And; _ }, a, b) -> And (aux a, aux b)
      | _ -> field_error t "expected pkg-formula"
    in
    OpamFormula.ands (List.map l ~f:aux)
  in
  parse_list l
;;

let ast_feature (t : Lexer.t) (v : value) =
  let rec depth (v : value) =
    match v.pelem with
    | Option (x, _) -> 1 + depth x
    | _ -> 0
  in
  let rec wrap n (v : value) : value =
    if n <= 0
    then v
    else
      wrap
        (n - 1)
        { pos = OpamTypesBase.pos_null
        ; pelem = Option (v, { pos = OpamTypesBase.pos_null; pelem = [] })
        }
  in
  match (wrap (2 - depth v) v).pelem with
  | Option ({ pelem = Option (a, { pelem = b; _ }); _ }, { pelem = [ c ]; _ }) ->
    let var = ast_try t OpamVariable.of_string (ast_ident t a) in
    let formula = ast_pkg_formula_items t b in
    let doc = ast_string t c in
    var, formula, doc
  | _ -> field_error t "expected feature"
;;

let ast_depexts (t : Lexer.t) (v : value) =
  let ast_syspkgs v =
    ast_map_list t (fun x -> ast_try t OpamSysPkg.of_string (ast_string t x)) v
    |> OpamSysPkg.Set.of_list
  in
  try
    ast_map_list
      ~depth:2
      t
      (fun item ->
         let a, b = ast_option_pair item in
         ast_syspkgs a, ast_filter t b)
      v
  with
  | Field_error _ ->
    let rec filter_of_taglist : string list -> OpamTypes.filter = function
      | [] -> FBool true
      | [ s ] -> FString s
      | s :: r -> FAnd (FString s, filter_of_taglist r)
    in
    ast_map_list
      ~depth:3
      t
      (fun item ->
         let tags, pkgs =
           ast_pair
             t
             (fun a -> filter_of_taglist (ast_map_list t (ast_string t) a))
             ast_syspkgs
             item
         in
         pkgs, tags)
      v
;;

let ast_ocaml_version (t : Lexer.t) (v : value) =
  let ast_compiler_version (v : value) =
    match v.pelem with
    | Ident "system" -> "system"
    | String s -> s
    | _ -> field_error t "expected compiler-version"
  in
  let rec parse_list l =
    let rec aux (v : value) =
      match v.pelem with
      | Prefix_relop (op, x) -> OpamFormula.Atom (op.pelem, ast_compiler_version x)
      | Logop ({ pelem = `And; _ }, a, b) -> And (aux a, aux b)
      | Logop ({ pelem = `Or; _ }, a, b) -> Or (aux a, aux b)
      | Pfxop ({ pelem = `Not; _ }, x) ->
        OpamFormula.neg (fun (op, s) -> OpamFormula.neg_relop op, s) (aux x)
      | Group { pelem = g; _ } -> Block (parse_list g)
      | _ -> field_error t "expected constraint"
    in
    OpamFormula.ands (List.map l ~f:aux)
  in
  parse_list (ast_list_items (ast_unwrap_list_depth 1 v))
;;

let ast_os_constraint (t : Lexer.t) (v : value) =
  let rec parse_list l =
    let rec aux (v : value) =
      match v.pelem with
      | Group { pelem = g; _ } -> OpamFormula.Block (parse_list g)
      | String s -> Atom (true, s)
      | Logop ({ pelem = `And; _ }, a, b) -> And (aux a, aux b)
      | Logop ({ pelem = `Or; _ }, a, b) -> Or (aux a, aux b)
      | Pfxop ({ pelem = `Not; _ }, x) -> OpamFormula.neg (fun (b, s) -> not b, s) (aux x)
      | _ -> field_error t "expected os-constraint"
    in
    OpamFormula.ors (List.map l ~f:aux)
  in
  parse_list (ast_list_items v)
;;

let parse_rare_field (t : Lexer.t) key_id (opam : OpamFile.OPAM.t) : OpamFile.OPAM.t =
  match key_id with
  | 20 -> { opam with run_test = parse_commands t }
  | 22 -> { opam with remove = parse_commands t }
  | 35 ->
    skip_value t;
    opam
  | 40 -> { opam with deprecated_build_test = parse_commands t }
  | 41 -> { opam with deprecated_build_doc = parse_commands t }
  | _ ->
    let v = parse_value_null_pos t in
    (match key_id with
     | 0 -> { opam with name = Some (ast_pkgname t v) }
     | 1 ->
       { opam with
         version = Some (ast_try t OpamPackage.Version.of_string (ast_string_tr t v))
       }
     | 15 -> { opam with conflict_class = ast_map_list ~depth:1 t (ast_pkgname t) v }
     | 17 ->
       let flags =
         ast_map_list
           ~depth:1
           t
           (fun x -> OpamTypesBase.pkg_flag_of_string (ast_ident t x))
           v
         |> List.filter ~f:(function
           | OpamTypes.Pkgflag_Unknown _ -> false
           | _ -> true)
       in
       { opam with flags = Stdlib.List.sort_uniq Stdlib.compare (flags @ opam.flags) }
     | 18 -> { opam with env = ast_map_list ~depth:2 t (ast_env_binding t) v }
     | 23 -> { opam with substs = ast_map_list ~depth:1 t (ast_basename t) v }
     | 24 ->
       { opam with
         patches =
           ast_map_list
             ~depth:1
             t
             (fun x ->
                let a, b = ast_option_pair x in
                ast_basename t a, ast_opt_filter t b)
             v
       }
     | 25 -> { opam with build_env = ast_map_list ~depth:2 t (ast_env_binding t) v }
     | 26 -> { opam with features = ast_map_list ~depth:1 t (ast_feature t) v }
     | 27 ->
       { opam with
         messages =
           ast_map_list
             ~depth:1
             t
             (fun x ->
                let a, b = ast_option_pair x in
                ast_string_tr t a, ast_opt_filter t b)
             v
       }
     | 28 ->
       { opam with
         post_messages =
           ast_map_list
             ~depth:1
             t
             (fun x ->
                let a, b = ast_option_pair x in
                ast_string_tr t a, ast_opt_filter t b)
             v
       }
     | 29 -> { opam with depexts = ast_depexts t v }
     | 30 ->
       { opam with
         libraries =
           ast_map_list
             ~depth:1
             t
             (fun x ->
                let a, b = ast_option_pair x in
                ast_string t a, ast_opt_filter t b)
             v
       }
     | 31 ->
       { opam with
         syntax =
           ast_map_list
             ~depth:1
             t
             (fun x ->
                let a, b = ast_option_pair x in
                ast_string t a, ast_opt_filter t b)
             v
       }
     | 33 ->
       { opam with
         pin_depends =
           ast_map_list
             ~depth:2
             t
             (ast_pair
                t
                (fun a -> ast_try t OpamPackage.of_string (ast_string t a))
                (ast_url t))
             v
       }
     | 34 ->
       { opam with
         extra_files =
           Some (ast_map_list ~depth:2 t (ast_pair t (ast_basename t) (ast_hash t)) v)
       }
     | 36 -> { opam with ocaml_version = Some (ast_ocaml_version t v) }
     | 37 -> { opam with os = ast_os_constraint t v }
     | 38 -> { opam with descr = Some (OpamFile.Descr.create (ast_string_tr t v)) }
     | 39 ->
       let parse_opt_basename = function
         | [] -> None
         | [ x ] -> Some (ast_basename t x)
         | _ -> field_error t "expected basename"
       in
       { opam with
         extra_sources =
           ast_map_list
             ~depth:2
             t
             (fun item ->
                let (u, b), h =
                  ast_pair
                    t
                    (fun a ->
                       let u, bs = ast_option_pair a in
                       ast_url t u, parse_opt_basename bs)
                    (ast_hash t)
                    item
                in
                let base =
                  match b with
                  | Some b -> b
                  | None -> OpamFilename.Base.of_string (OpamUrl.basename u)
                in
                base, OpamFile.URL.create ~checksum:[ h ] u)
             v
       }
     | _ ->
       Code_error.raise "Unexpected rare opam field key_id" [ "key_id", Dyn.int key_id ])
;;

let bad_format_file filename msg =
  raise
    (OpamPp.Bad_format (Some (OpamTypesBase.pos_file (OpamFilename.raw filename)), msg))
;;

type opam_state =
  { mutable rare_opam : OpamFile.OPAM.t
  ; mutable seen_lo : int
  ; mutable seen_hi : int
  ; mutable opam_version : OpamVersion.t option
  ; mutable opam_version_2_1 : bool
  ; mutable synopsis : string option
  ; mutable descr_body : string option
  ; mutable maintainer : string list
  ; mutable author : string list
  ; mutable author_fallback : string list option
  ; mutable license : string list
  ; mutable tags : string list
  ; mutable homepage : string list
  ; mutable doc : string list
  ; mutable bug_reports : string list
  ; mutable depends : OpamTypes.filtered_formula
  ; mutable depopts : OpamTypes.filtered_formula
  ; mutable conflicts : OpamTypes.filtered_formula
  ; mutable available : OpamTypes.filter
  ; mutable build : OpamTypes.command list
  ; mutable install : OpamTypes.command list
  ; mutable dev_repo : OpamUrl.t option
  ; mutable url : OpamFile.URL.t option
  ; mutable extensions : value String.Map.t
  ; mutable extra_sources : (OpamFilename.Base.t * OpamFile.URL.t) list
  ; mutable format_errors : (string * OpamPp.bad_format) list
  ; mutable trap_exceptions : bool
  ; mutable cur_key_id : int
  ; mutable cur_val_start : int
  }

let[@inline] is_seen (st : opam_state) key_id =
  if key_id < 30
  then st.seen_lo land (1 lsl key_id) <> 0
  else st.seen_hi land (1 lsl (key_id - 30)) <> 0
;;

let[@inline] mark_seen (st : opam_state) key_id =
  if key_id < 30
  then st.seen_lo <- st.seen_lo lor (1 lsl key_id)
  else st.seen_hi <- st.seen_hi lor (1 lsl (key_id - 30))
;;

let some_format_version = Some OpamFile.OPAM.format_version

let[@inline never] parse_opam_version_slow
                     (t : Lexer.t)
                     (st : opam_state)
                     ~is_first
                     ~item_start
                     ~val_start
  =
  let ver_opt =
    if not (is_string t.kind)
    then (
      skip_value t;
      None)
    else (
      let s = Lexer.str_val t in
      let is_2_0 = String.equal s "2.0" in
      let parsed_ver = if is_2_0 then 2, 0 else nopatch s in
      if is_first
      then (
        st.opam_version_2_1 <- parsed_ver >= (2, 1);
        st.trap_exceptions <- parsed_ver > (2, 1));
      Lexer.next t;
      if is_atom_value_cont t.kind
      then (
        Lexer.rewind t val_start;
        skip_value t;
        None)
      else (
        if not is_first
        then (
          let err =
            if st.opam_version_2_1
            then Some "opam-version cannot be repeated"
            else if parsed_ver > (2, 0)
            then Some "opam-version must be the first non-comment line"
            else None
          in
          Option.iter err ~f:(fun msg ->
            raise
              (OpamPp.Bad_format (Some (Lexer.pos_of_offsets t item_start t.stop_pos), msg))));
        if is_2_0 then some_format_version else Some (OpamVersion.of_string s)))
  in
  if Option.is_some st.opam_version
  then bad_format_file t.filename "Duplicate 'opam-version:' field";
  match ver_opt with
  | None -> bad_format_file t.filename "expected string"
  | Some _ as v -> st.opam_version <- v
;;

let parse_opam_version_field
      (t : Lexer.t)
      (st : opam_state)
      ~is_first
      ~item_start
      ~val_start
  =
  if
    is_first
    && t.kind == String
    && t.stop_pos - t.start_pos = 5
    && Bytes.equal_string_unchecked t.raw_buf ~pos:(t.start_pos + 1) ~len:3 "2.0"
  then (
    Lexer.next t;
    if not (is_atom_value_cont t.kind)
    then st.opam_version <- some_format_version
    else (
      Lexer.rewind t val_start;
      skip_value t;
      bad_format_file t.filename "expected string"))
  else parse_opam_version_slow t st ~is_first ~item_start ~val_start
;;

let parse_top_section (t : Lexer.t) (st : opam_state) ~key_id ~item_start ~item_len =
  let sec_name = parse_section_header t in
  match key_id with
  | 43 ->
    if Option.is_some sec_name
    then
      st.format_errors
      <- skip_section_err t "url" item_start "Unexpected section title"
         :: st.format_errors
    else if Option.is_some st.url
    then
      st.format_errors
      <- skip_section_err t "url" item_start "Duplicate section url" :: st.format_errors
    else (
      match parse_url_section t ~sec_start:item_start with
      | Error sec_stop ->
        st.format_errors
        <- mk_err t "url" item_start sec_stop "missing URL" :: st.format_errors
      | Ok (url, errs) ->
        if not (List.is_empty errs)
        then
          List.iter errs ~f:(fun (name, bf) ->
            st.format_errors <- ("url." ^ name, bf) :: st.format_errors);
        st.url <- Some url)
  | 44 ->
    (match sec_name with
     | None ->
       st.format_errors
       <- skip_section_err t "extra-source" item_start "missing extra-source name"
          :: st.format_errors
     | Some sname ->
       if
         List.exists st.extra_sources ~f:(fun (b, _) ->
           String.equal (OpamFilename.Base.to_string b) sname)
       then
         st.format_errors
         <- skip_section_err t "extra-source" item_start "Duplicate section extra-source"
            :: st.format_errors
       else (
         match parse_url_section t ~sec_start:item_start with
         | Error sec_stop ->
           st.format_errors
           <- mk_err t "extra-source" item_start sec_stop "missing URL"
              :: st.format_errors
         | Ok (url, _) ->
           st.extra_sources
           <- (OpamFilename.Base.of_string sname, url) :: st.extra_sources))
  | _ ->
    let k = Bytes.sub_string_unchecked t.raw_buf ~pos:item_start ~len:item_len in
    st.format_errors
    <- skip_section_err t k item_start ("Invalid section " ^ k) :: st.format_errors
;;

let parse_opam_file ~contents ~filename : OpamFile.OPAM.t =
  let t = Lexer.create ~filename contents in
  let buf = t.raw_buf in
  let st =
    { rare_opam = OpamFile.OPAM.empty
    ; seen_lo = 0
    ; seen_hi = 0
    ; opam_version = None
    ; opam_version_2_1 = false
    ; synopsis = None
    ; descr_body = None
    ; maintainer = []
    ; author = []
    ; author_fallback = None
    ; license = []
    ; tags = []
    ; homepage = []
    ; doc = []
    ; bug_reports = []
    ; depends = OpamFormula.Empty
    ; depopts = OpamFormula.Empty
    ; conflicts = OpamFormula.Empty
    ; available = OpamTypes.FBool true
    ; build = []
    ; install = []
    ; dev_repo = None
    ; url = None
    ; extensions = String.Map.empty
    ; extra_sources = []
    ; format_errors = []
    ; trap_exceptions = false
    ; cur_key_id = -1
    ; cur_val_start = 0
    }
  in
  let first_item = ref true in
  (try
     Lexer.next t;
     while t.kind != Eof do
       try
         while t.kind != Eof do
           if not (is_ident t.kind) then parse_error t "Parse error";
           let item_start = t.start_pos in
           let item_len = t.stop_pos - item_start in
           let key_id = classify_top_key buf item_start item_len in
           let is_first = !first_item in
           first_item := false;
           Lexer.next t;
           if t.kind == Colon
           then (
             let val_start = t.stop_pos in
             Lexer.next t;
             if key_id = 45
             then (
               let k = Bytes.sub_string_unchecked buf ~pos:item_start ~len:item_len in
               st.extensions <- String.Map.set st.extensions k (parse_value_ast t))
             else if key_id = 42
             then parse_opam_version_field t st ~is_first ~item_start ~val_start
             else if key_id < 0 || key_id >= 42 || is_seen st key_id
             then (
               let is_unknown = key_id < 0 || key_id >= 42 in
               let k =
                 if is_unknown
                 then Bytes.sub_string_unchecked buf ~pos:item_start ~len:item_len
                 else Array.unsafe_get top_key_names key_id
               in
               st.format_errors
               <- skip_bad_field t ~is_unknown ~k ~item_start :: st.format_errors)
             else (
               mark_seen st key_id;
               st.cur_key_id <- key_id;
               st.cur_val_start <- val_start;
               match key_id with
               | 2 -> st.synopsis <- Some (expect_stripped_string t)
               | 3 -> st.descr_body <- Some (expect_stripped_string t)
               | 4 -> st.maintainer <- parse_list_depth1 t expect_string
               | 5 -> st.author <- parse_list_depth1 t expect_string
               | 6 -> st.author_fallback <- Some (parse_list_depth1 t expect_string)
               | 7 -> st.license <- parse_list_depth1 t expect_string
               | 8 -> st.tags <- parse_list_depth1 t expect_string
               | 9 -> st.homepage <- parse_list_depth1 t expect_string
               | 10 -> st.doc <- parse_list_depth1 t expect_string
               | 11 -> st.bug_reports <- parse_list_depth1 t expect_string
               | 12 -> st.depends <- parse_pkg_formula ~conj:true t
               | 13 -> st.depopts <- parse_pkg_formula ~conj:false t
               | 14 -> st.conflicts <- parse_pkg_formula ~conj:false t
               | 16 ->
                 let f =
                   if t.kind == Lbracket
                   then (
                     Lexer.next t;
                     let f =
                       if t.kind == Rbracket
                       then OpamTypes.FBool true
                       else parse_single_filter t Rbracket
                     in
                     Lexer.next t;
                     f)
                   else parse_filter_expr t
                 in
                 if is_value_cont t.kind then field_error t "unexpected continuation";
                 st.available <- f
               | 19 -> st.build <- parse_commands t
               | 21 -> st.install <- parse_commands t
               | 32 -> st.dev_repo <- Some (parse_url_tok None t)
               | _ -> st.rare_opam <- parse_rare_field t key_id st.rare_opam))
           else (
             match t.kind with
             | Lbrace | String | String_triple | String_slow ->
               parse_top_section t st ~key_id ~item_start ~item_len
             | _ -> parse_error t "Parse error")
         done
       with
       | Field_error (spos, epos, msg) ->
         Lexer.rewind t st.cur_val_start;
         skip_value t;
         st.format_errors
         <- mk_err t (Array.unsafe_get top_key_names st.cur_key_id) spos epos msg
            :: st.format_errors
     done
   with
   | (OpamPp.Bad_format _ | OpamPp.Bad_version _) as e -> raise e
   | Parse_error (pos, msg) ->
     if not st.trap_exceptions then raise (OpamPp.Bad_format (Some pos, msg))
   | Lexer.Error msg ->
     if not st.trap_exceptions
     then
       raise
         (OpamPp.Bad_format (Some (Lexer.pos_of_offsets t t.start_pos t.stop_pos), msg)));
  let opam_version =
    match st.opam_version with
    | Some v when v == OpamFile.OPAM.format_version -> v
    | v_opt ->
      validate_opam_version
        ~format_version:OpamFile.OPAM.format_version
        ~pos:(OpamTypesBase.pos_file (OpamFilename.raw filename))
        v_opt;
      Option.value v_opt ~default:OpamFile.OPAM.format_version
  in
  let author =
    match st.author_fallback with
    | None -> st.author
    | Some af ->
      if List.is_empty st.author
      then af
      else (
        st.format_errors
        <- ( "author"
           , ( Some (OpamTypesBase.pos_file (OpamFilename.raw filename))
             , "multiple \"authors:\" fields" ) )
           :: st.format_errors;
        st.author)
  in
  let base = st.rare_opam in
  let descr =
    match base.descr with
    | Some _ as d -> d
    | None ->
      (match st.synopsis, st.descr_body with
       | None, None -> None
       | s, b ->
         Some
           (OpamFile.Descr.make
              ~synopsis:(Option.value s ~default:"")
              ~body:(Option.value b ~default:"")))
  in
  let depopts =
    if not (is_seen st 13)
    then st.depopts
    else OpamFile.OPAM.cleanup_depopts opam_version ~pos:OpamTypesBase.pos_null st.depopts
  in
  let conflicts =
    if not (is_seen st 14)
    then st.conflicts
    else
      OpamFile.OPAM.cleanup_conflicts
        opam_version
        ~pos:OpamTypesBase.pos_null
        st.conflicts
  in
  let dev_repo =
    match st.dev_repo with
    | None -> None
    | Some u ->
      let u' =
        OpamFile.OPAM.cleanup_dev_repo opam_version ~pos:OpamTypesBase.pos_null u
      in
      if u' == u then st.dev_repo else Some u'
  in
  let extra_sources =
    match st.extra_sources with
    | [] -> base.extra_sources
    | [ _ ] as l -> l
    | entries ->
      List.sort entries ~compare:(fun (x, _) (y, _) ->
        Ordering.of_int (OpamFilename.Base.compare x y))
  in
  let flags = OpamFile.OPAM.flags_of_tags ~init:base.flags st.tags in
  OpamFile.OPAM.post_parse
    ~filename
    { base with
      opam_version
    ; depends = st.depends
    ; depopts
    ; conflicts
    ; available = st.available
    ; flags
    ; build = st.build
    ; install = st.install
    ; extra_sources
    ; dev_repo
    ; maintainer = st.maintainer
    ; author
    ; license = st.license
    ; tags = st.tags
    ; homepage = st.homepage
    ; doc = st.doc
    ; bug_reports = st.bug_reports
    ; extensions = st.extensions
    ; url = st.url
    ; descr
    ; format_errors = st.format_errors
    }
;;

let v_1_3_dev3 = OpamVersion.of_string "1.3~dev3"

let parse_dot_config ~contents ~filename
  : (OpamVariable.t * OpamTypes.variable_contents) list
  =
  let file =
    try parse ~filename contents with
    | Parse_error (pos, msg) -> raise (OpamPp.Bad_format (Some pos, msg))
  in
  let parse_var_contents (v : value) : OpamTypes.variable_contents =
    match v.pelem with
    | Bool b -> B b
    | String s -> S s
    | List { pelem = items; _ } ->
      L
        (List.map items ~f:(function
           | { pelem = String s; _ } -> s
           | { pos; _ } -> raise (OpamPp.Bad_format (Some pos, "expected string"))))
    | _ -> raise (OpamPp.Bad_format (Some v.pos, "expected bool, string or string list"))
  in
  let parse_vars items =
    List.map items ~f:(function
      | { pelem = Variable (k, v); _ } ->
        OpamVariable.of_string k.pelem, parse_var_contents v
      | { pos; _ } -> raise (OpamPp.Bad_format (Some pos, "expected variable binding")))
  in
  let opam_version =
    List.find_map file.file_contents ~f:(function
      | { pelem = Variable ({ pelem = "opam-version"; _ }, { pelem = String s; _ }); _ }
        -> Some (OpamVersion.of_string s)
      | _ -> None)
  in
  match opam_version with
  | Some v when OpamVersion.compare v v_1_3_dev3 > 0 ->
    validate_opam_version
      ~optional:true
      ~format_version:OpamFile.OPAM.format_version
      ~pos:(OpamTypesBase.pos_file (OpamFilename.raw filename))
      opam_version;
    List.find_map file.file_contents ~f:(function
      | { pelem =
            Section
              { section_kind = { pelem = "variables"; _ }
              ; section_name = None
              ; section_items = { pelem = items; _ }
              }
        ; _
        } -> Some (parse_vars items)
      | _ -> None)
    |> Option.value ~default:[]
  | _ -> parse_vars file.file_contents
;;
