{
module Kind = struct
  type t =
    | Eof
    | Ident
    | Ident_scoped
    | String
    | String_triple
    | String_slow
    | Int
    | Bool_true
    | Bool_false
    | Lbracket
    | Rbracket
    | Lpar
    | Rpar
    | Rbrace
    | Colon
    | Pfxop_not
    | Pfxop_defined
    | Lbrace
    | And
    | Or
    | Relop_eq
    | Relop_neq
    | Relop_geq
    | Relop_gt
    | Relop_leq
    | Relop_lt
    | Envop_pluseq
    | Envop_eqplus
    | Envop_eqpluseq
    | Envop_coloneq
    | Envop_eqcolon
end

exception Error of string

type t =
  { mutable lexbuf : Lexing.lexbuf option
  ; raw_buf : bytes
  ; raw_len : int
  ; filename : string
  ; mutable kind : Kind.t
  ; mutable str : string
  ; mutable int_val : int
  ; mutable start_pos : int
  ; mutable stop_pos : int
  ; mutable buf : Buffer.t option
  ; mutable lc_pos : int
  ; mutable lc_line : int
  ; mutable lc_bol : int
  ; mutable null_pos : bool
  }

let get_lexbuf t pos =
  match t.lexbuf with
  | Some lb ->
    lb.lex_curr_pos <- pos;
    lb
  | None ->
    let lb =
      { Lexing.refill_buff = (fun lb -> lb.lex_eof_reached <- true)
      ; lex_buffer = t.raw_buf
      ; lex_buffer_len = t.raw_len
      ; lex_abs_pos = 0
      ; lex_start_pos = pos
      ; lex_curr_pos = pos
      ; lex_last_pos = pos
      ; lex_last_action = 0
      ; lex_eof_reached = true
      ; lex_mem = [||]
      ; lex_start_p = Lexing.dummy_pos
      ; lex_curr_p = Lexing.dummy_pos
      }
    in
    t.lexbuf <- Some lb;
    lb
;;

let create ~filename contents =
  { lexbuf = None
  ; raw_buf = Bytes.unsafe_of_string contents
  ; raw_len = String.length contents
  ; filename
  ; kind = Eof
  ; str = ""
  ; int_val = 0
  ; start_pos = 0
  ; stop_pos = 0
  ; buf = None
  ; lc_pos = 0
  ; lc_line = 1
  ; lc_bol = 0
  ; null_pos = false
  }
;;

let lexing_pos_of_offset t offset =
  let pos, line, bol =
    if offset >= t.lc_pos then t.lc_pos, t.lc_line, t.lc_bol else 0, 1, 0
  in
  let len = offset - pos in
  let line, bol =
    if len <= 0
    then line, bol
    else (
      let n = Stdune.Bytes.count_in_range_unchecked t.raw_buf ~pos ~len '\n' in
      if n = 0
      then line, bol
      else (
        let last_nl =
          Stdune.Bytes.rindex_in_range_unchecked t.raw_buf ~pos ~len '\n'
        in
        line + n, last_nl + 1))
  in
  t.lc_pos <- offset;
  t.lc_line <- line;
  t.lc_bol <- bol;
  { Lexing.pos_fname = t.filename
  ; pos_lnum = line
  ; pos_bol = bol
  ; pos_cnum = offset
  }
;;

let pos_of_offsets t start_pos stop_pos : Stdune.Loc.t =
  let start = lexing_pos_of_offset t start_pos in
  let stop = lexing_pos_of_offset t stop_pos in
  Stdune.Loc.create ~start ~stop
;;

let[@inline] current_pos t : Stdune.Loc.t =
  if t.null_pos then Stdune.Loc.none else pos_of_offsets t t.start_pos t.stop_pos
;;

let[@inline] lexeme t =
  Stdune.Bytes.sub_string_unchecked
    t.raw_buf ~pos:t.start_pos ~len:(t.stop_pos - t.start_pos)
;;

let[@inline] str_val t =
  match t.kind with
  | String ->
    let len = t.stop_pos - t.start_pos - 2 in
    if len = 0
    then ""
    else Stdune.Bytes.sub_string_unchecked t.raw_buf ~pos:(t.start_pos + 1) ~len
  | String_triple ->
    let len = t.stop_pos - t.start_pos - 6 in
    if len = 0
    then ""
    else Stdune.Bytes.sub_string_unchecked t.raw_buf ~pos:(t.start_pos + 3) ~len
  | _ -> t.str
;;

let get_buf t =
  match t.buf with
  | Some b ->
    Buffer.clear b;
    b
  | None ->
    let b = Buffer.create 64 in
    t.buf <- Some b;
    b
;;

let[@inline] record t (lb : Lexing.lexbuf) (kind : Kind.t) =
  t.kind <- kind;
  t.start_pos <- lb.lex_start_pos;
  t.stop_pos <- lb.lex_curr_pos
;;

let error t (lb : Lexing.lexbuf) msg =
  record t lb t.kind;
  raise (Error msg)
;;

let[@inline] hex_val c =
  let d = Char.code c in
  if d >= 97 then d - 87 else if d >= 65 then d - 55 else d - 48
;;
}

let eol = '\r'? '\n'
let space = [' ' '\t']
let alpha = ['a'-'z' 'A'-'Z']
let digit = ['0'-'9']
let hex = ['0'-'9' 'a'-'f' 'A'-'F']
let ichar = alpha | digit | ['_' '-']
let id = ichar* alpha ichar*
let ident = (id | '_') ('+' (id | '_'))* (':' id)?
let int = '-'? ['0'-'9'] ['0'-'9' '_']*

rule token t = parse
| space+ | eol | '#' [^ '\n']* { token t lexbuf }
| "(*" { comment t 1 lexbuf; token t lexbuf }
| ':' { record t lexbuf Colon }
| '{' { record t lexbuf Lbrace }
| '}' { record t lexbuf Rbrace }
| '[' { record t lexbuf Lbracket }
| ']' { record t lexbuf Rbracket }
| '(' { record t lexbuf Lpar }
| ')' { record t lexbuf Rpar }
| '&' { record t lexbuf And }
| '|' { record t lexbuf Or }
| '=' { record t lexbuf Relop_eq }
| "!=" { record t lexbuf Relop_neq }
| ">=" | '~' { record t lexbuf Relop_geq }
| '>' { record t lexbuf Relop_gt }
| "<=" { record t lexbuf Relop_leq }
| '<' { record t lexbuf Relop_lt }
| '!' { record t lexbuf Pfxop_not }
| '?' { record t lexbuf Pfxop_defined }
| "+=" { record t lexbuf Envop_pluseq }
| "=+" { record t lexbuf Envop_eqplus }
| "=+=" { record t lexbuf Envop_eqpluseq }
| ":=" { record t lexbuf Envop_coloneq }
| "=:" { record t lexbuf Envop_eqcolon }
| "=:=" { error t lexbuf "\"=:=\" is not a valid environment update operator" }
| "true" { record t lexbuf Bool_true }
| "false" { record t lexbuf Bool_false }
| '"' | "\"\"\"" {
    let spos = lexbuf.lex_start_pos in
    let b = get_buf t in
    string_slow t (lexbuf.lex_curr_pos - spos = 3) b lexbuf;
    t.kind <- String_slow;
    t.str <- Buffer.contents b;
    t.start_pos <- spos;
    t.stop_pos <- lexbuf.lex_curr_pos
  }
| int {
    let sp = lexbuf.lex_start_pos in
    let len = lexbuf.lex_curr_pos - sp in
    let n =
      try int_of_string (Bytes.sub_string lexbuf.lex_buffer sp len) with
      | Failure _ -> error t lexbuf "integer literal overflow"
    in
    record t lexbuf Int;
    t.int_val <- n
  }
| ident { record t lexbuf Ident_scoped }
| eof { record t lexbuf Eof }
| _ {
    let tok = Bytes.sub_string lexbuf.lex_buffer lexbuf.lex_start_pos 1 in
    error t lexbuf (Printf.sprintf "'%s' is not a valid token" tok)
  }

and string_slow t triple b = parse
| '"' { if triple then string_triple_quote t b lexbuf }
| [^ '\\' '"' '\r' '\n']+ {
    Buffer.add_subbytes
      b
      lexbuf.lex_buffer
      lexbuf.lex_start_pos
      (lexbuf.lex_curr_pos - lexbuf.lex_start_pos);
    string_slow t triple b lexbuf
  }
| eol {
    Buffer.add_char b '\n';
    string_slow t triple b lexbuf
  }
| '\\' {
    let c = escape t lexbuf in
    if c >= 0 then Buffer.add_char b (Char.unsafe_chr c);
    string_slow t triple b lexbuf
  }
| _ as c { Buffer.add_char b c; string_slow t triple b lexbuf }
| eof { error t lexbuf "unterminated string" }

and string_triple_quote t b = parse
| "\"\"" { () }
| "" { Buffer.add_char b '"'; string_slow t true b lexbuf }

and escape t = parse
| eol space* { -1 }
| ('\\' | '"' | '\'' | ' ') as c { Char.code c }
| 'n' { Char.code '\n' }
| 'r' { Char.code '\r' }
| 't' { Char.code '\t' }
| 'b' { Char.code '\b' }
| (digit as d1) (digit as d2) (digit as d3) {
    let c =
      (100 * (Char.code d1 - 48))
      + (10 * (Char.code d2 - 48))
      + (Char.code d3 - 48)
    in
    if c > 255 then error t lexbuf "illegal escape sequence" else c
  }
| 'x' (hex as h1) (hex as h2) { (hex_val h1 lsl 4) + hex_val h2 }
| "" { error t lexbuf "illegal escape sequence" }

and comment t n = parse
| "*)" { if n > 1 then comment t (n - 1) lexbuf }
| "(*" { comment t (n + 1) lexbuf }
| [^ '*' '(']+ { comment t n lexbuf }
| _ { comment t n lexbuf }
| eof { error t lexbuf "unterminated comment" }

{
let ichar_set =
  Stdune.Bytes.Ascii_set.of_predicate (function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true
    | _ -> false)
;;

let[@inline] try_scan_simple_ident (buf : bytes) len pos =
  let j =
    Stdune.Bytes.skip_while_ascii_set_unchecked
      buf ~pos:(pos + 1) ~len:(len - pos - 1) ichar_set
  in
  if j >= len
  then j
  else (
    let c2 = Bytes.unsafe_get buf j in
    if c2 <> '+'
       && (c2 <> ':' || j + 1 >= len || Bytes.unsafe_get buf (j + 1) <= ' ')
    then j
    else -1)
;;

let[@inline] set_fast t (kind : Kind.t) sp ep =
  t.kind <- kind;
  t.start_pos <- sp;
  t.stop_pos <- ep
;;

let[@inline] two_char_fast t (buf : bytes) len pos ch k2 k1 =
  if pos + 1 < len && Bytes.unsafe_get buf (pos + 1) = ch
  then set_fast t k2 pos (pos + 2)
  else set_fast t k1 pos (pos + 1)
;;

let[@inline never] fallback_fast t pos = token t (get_lexbuf t pos)

let[@inline never] rec skip_ws_comments_fast (buf : bytes) len pos =
  if pos >= len
  then pos
  else (
    match Bytes.unsafe_get buf pos with
    | ' ' | '\t' | '\n' -> skip_ws_comments_fast buf len (pos + 1)
    | '\r' when pos + 1 < len && Bytes.unsafe_get buf (pos + 1) = '\n' ->
      skip_ws_comments_fast buf len (pos + 2)
    | '#' ->
      let nl =
        Stdune.Bytes.index_in_range_unchecked
          buf ~pos:(pos + 1) ~len:(len - pos - 1) '\n'
      in
      if nl < 0 then len else skip_ws_comments_fast buf len (nl + 1)
    | _ -> pos)
;;

let rec scan_triple_loop (buf : bytes) len p =
  if p >= len
  then -1
  else (
    let j =
      Stdune.Bytes.index_any3_unchecked buf ~pos:p ~len:(len - p) '"' '\\' '\r'
    in
    if j < 0 || Bytes.unsafe_get buf j <> '"'
    then -1
    else if j + 2 < len
            && Bytes.unsafe_get buf (j + 1) = '"'
            && Bytes.unsafe_get buf (j + 2) = '"'
    then j
    else scan_triple_loop buf len (j + 1))
;;

let rec skip_ws_fast (buf : bytes) len pos =
  if pos >= len
  then pos
  else (
    let c = Bytes.unsafe_get buf pos in
    if c > ' ' && c <> '#'
    then pos
    else if c = ' ' || c = '\n' || c = '\t'
    then skip_ws_fast buf len (pos + 1)
    else skip_ws_comments_fast buf len pos)
;;

let next t =
  let buf = t.raw_buf in
  let len = t.raw_len in
  let pos = skip_ws_fast buf len t.stop_pos in
  if pos >= len
  then set_fast t Eof pos pos
  else (
    match Bytes.unsafe_get buf pos with
    | '"' ->
      let start = pos + 1 in
      if start + 1 < len
         && Bytes.unsafe_get buf start = '"'
         && Bytes.unsafe_get buf (start + 1) = '"'
      then (
        let j = scan_triple_loop buf len (pos + 3) in
        if j >= 0
        then set_fast t String_triple pos (j + 3)
        else fallback_fast t pos)
      else (
        let j =
          Stdune.Bytes.index_any3_unchecked
            buf ~pos:start ~len:(len - start) '"' '\\' '\r'
        in
        if j >= 0 && Bytes.unsafe_get buf j = '"'
        then set_fast t String pos (j + 1)
        else fallback_fast t pos)
    | ('a' .. 'z' | 'A' .. 'Z') as c ->
      let j = try_scan_simple_ident buf len pos in
      if j < 0
      then fallback_fast t pos
      else (
        let slen = j - pos in
        let kind : Kind.t =
          if slen = 4 && c = 't'
             && Bytes.unsafe_get buf (pos + 1) = 'r'
             && Bytes.unsafe_get buf (pos + 2) = 'u'
             && Bytes.unsafe_get buf (pos + 3) = 'e'
          then Bool_true
          else if slen = 5 && c = 'f'
                  && Bytes.unsafe_get buf (pos + 1) = 'a'
                  && Bytes.unsafe_get buf (pos + 2) = 'l'
                  && Bytes.unsafe_get buf (pos + 3) = 's'
                  && Bytes.unsafe_get buf (pos + 4) = 'e'
          then Bool_false
          else Ident
        in
        set_fast t kind pos j)
    | '{' -> set_fast t Lbrace pos (pos + 1)
    | '}' -> set_fast t Rbrace pos (pos + 1)
    | '[' -> set_fast t Lbracket pos (pos + 1)
    | ']' -> set_fast t Rbracket pos (pos + 1)
    | ')' -> set_fast t Rpar pos (pos + 1)
    | '&' -> set_fast t And pos (pos + 1)
    | '|' -> set_fast t Or pos (pos + 1)
    | '~' -> set_fast t Relop_geq pos (pos + 1)
    | '?' -> set_fast t Pfxop_defined pos (pos + 1)
    | ':' -> two_char_fast t buf len pos '=' Envop_coloneq Colon
    | '(' ->
      if pos + 1 < len && Bytes.unsafe_get buf (pos + 1) = '*'
      then fallback_fast t pos
      else set_fast t Lpar pos (pos + 1)
    | '=' ->
      if pos + 1 < len
         &&
         let c1 = Bytes.unsafe_get buf (pos + 1) in
         c1 = '+' || c1 = ':'
      then fallback_fast t pos
      else set_fast t Relop_eq pos (pos + 1)
    | '>' -> two_char_fast t buf len pos '=' Relop_geq Relop_gt
    | '<' -> two_char_fast t buf len pos '=' Relop_leq Relop_lt
    | '!' -> two_char_fast t buf len pos '=' Relop_neq Pfxop_not
    | _ -> fallback_fast t pos)
;;

let[@inline] rewind t pos =
  t.stop_pos <- pos;
  next t
;;
}
