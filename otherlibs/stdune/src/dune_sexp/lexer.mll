{
open Import

module Token = struct
  type t =
    | Atom of Atom.t
    | Quoted_string of string
    | Lparen
    | Rparen
    | Eof
    | Template of Template.t
    | Comment of string list
    | Block_string of Block_string.t
end

type t = with_comments:bool -> Lexing.lexbuf -> Token.t

let error ?(delta = 0) lexbuf message =
  let start = Lexing.lexeme_start_p lexbuf in
  let loc =
    Loc.create ~start:{ start with pos_cnum = start.pos_cnum + delta }
      ~stop:(Lexing.lexeme_end_p lexbuf)
  in
  User_error.raise ~loc [ Pp.text message ]

let invalid_dune_or_jbuild lexbuf =
  let start = Lexing.lexeme_start_p lexbuf in
  let fname = Filename.basename start.pos_fname in
  error lexbuf (sprintf "Invalid %s file" fname)

type escape_sequence =
  | Newline
  | Other

let eval_decimal_char c = Char.code c - Char.code '0'

let eval_decimal_escape c1 c2 c3 =
  (eval_decimal_char c1 * 100)
  + (eval_decimal_char c2 * 10)
  + eval_decimal_char c3

let eval_hex_char c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> -1

let eval_hex_escape c1 c2 = (eval_hex_char c1 * 16) + eval_hex_char c2

type block_string_line_kind =
  | With_escape_sequences
  | Raw

module Template = struct
  include Template

  let dummy_loc = Loc.create ~start:Lexing.dummy_pos ~stop:Lexing.dummy_pos

  let add_text parts s =
    match (parts : Part.t list)  with
    | Text s' :: parts -> Part.Text (s' ^ s) :: parts
    | _ -> Text s :: parts

  let token parts ~quoted ~start (lexbuf : Lexing.lexbuf) =
    lexbuf.lex_start_p <- start;
    match (parts : Part.t list) with
    | [] | [Text ""] ->
      invalid_dune_or_jbuild lexbuf
    | [Text s] ->
      Token.Atom (Atom.of_string_unchecked s)
    | _ ->
      Token.Template
        { quoted
        ; loc = dummy_loc
        ; parts = List.rev parts
        }

  module Buffer : sig
    val new_token : unit -> unit
    val new_block_string : unit -> unit
    val get : unit -> Token.t
    val add_var : Part.t -> unit
    val add_text : string -> unit
    val add_text_c : char -> unit
    val get_block_string : unit -> Token.t
    val add_block_source : string -> unit
    val add_block_source_c : char -> unit
    val end_block_line : newline:string -> unit
  end = struct
    type state =
      | String
      | Template of Part.t list

    let text_buf = Buffer.create 256

    (* The source text of the current block string line, and of the ones
       before it in reverse order *)
    let block_line_buf = Buffer.create 256
    let block_lines = ref []

    let take_buf () =
      let contents = Buffer.contents text_buf in
      Buffer.clear text_buf;
      contents

    let state = ref String

    let new_token () =
      Buffer.clear text_buf;
      state := String
    ;;

    let new_block_string () =
      Buffer.clear block_line_buf;
      block_lines := []
    ;;

    let add_buf_to_parts parts =
      match take_buf () with
      | "" -> parts
      | t -> add_text parts t

    let get () =
      match !state with
      | String -> Token.Quoted_string (take_buf ())
      | Template parts ->
        state := String;
        begin match add_buf_to_parts parts with
        | [] -> assert false
        | [Text s] -> Quoted_string s
        | parts ->
          Token.Template
            { quoted = true
            ; loc = dummy_loc
            ; parts = List.rev parts
            }
        end

    let add_var v =
      match !state with
      | String ->
        state := Template (v :: add_buf_to_parts []);
      | Template parts ->
        let parts = add_buf_to_parts parts in
        state := Template (v::parts)

    let add_text s = Buffer.add_string text_buf s
    let add_text_c c = Buffer.add_char text_buf c

    let get_block_string () =
      let parts =
        match !state with
        | String -> add_buf_to_parts []
        | Template parts -> add_buf_to_parts parts
      in
      state := String;
      Token.Block_string
        { lines = List.rev !block_lines; parts = List.rev parts }

    let add_block_source s = Buffer.add_string block_line_buf s
    let add_block_source_c c = Buffer.add_char block_line_buf c

    (* The carriage return of a CRLF [newline] is kept in the line *)
    let end_block_line ~newline =
      Buffer.add_string block_line_buf newline;
      Buffer.truncate block_line_buf (Buffer.length block_line_buf - 1);
      block_lines := Buffer.contents block_line_buf :: !block_lines;
      Buffer.clear block_line_buf
  end
end
}

let comment_body = [^ '\n' '\r']*
let comment   = ';' comment_body
let newline   = '\r'? '\n'
let blank     = [' ' '\t' '\012']
let digit     = ['0'-'9']
let hexdigit  = ['0'-'9' 'a'-'f' 'A'-'F']

let atom_char = [^ ';' '(' ')' '"' '\000'-'\032' '\127'-'\255']
(* Characters of a quoted string that stand for themselves *)
let quoted_text = [^ '"' '\\' '%' '\n' '\r']

(* Characters of a block string line that stand for themselves *)
let raw_block_text = [^ '\n' '\r']
let block_text = raw_block_text # ['\\' '%']
let varname_char = atom_char # [ ':' '%' '{' '}' ]

rule token with_comments = parse
  | newline
    { Lexing.new_line lexbuf; token with_comments lexbuf }
  | blank+
    { token with_comments lexbuf }
  | comment
    { if with_comments then
        comment_trail [String.drop (Lexing.lexeme lexbuf) 1] lexbuf
      else
        token with_comments lexbuf
    }
  | '('
    { Token.Lparen }
  | ')'
    { Rparen }
  | '"'
    { let start = Lexing.lexeme_start_p lexbuf in
      Template.Buffer.new_token ();
      let token = start_quoted_string lexbuf in
      lexbuf.lex_start_p <- start;
      token
    }
  | eof
    { Eof }
  | ""
    { atom [] (Lexing.lexeme_start_p lexbuf) lexbuf }

and comment_trail acc = parse
  | newline blank* ';' (comment_body as s)
    { comment_trail (s :: acc) lexbuf }
  | ""
    { Token.Comment (List.rev acc) }

and atom acc start = parse
  | (atom_char # '%')+ as s
    { atom (Template.add_text acc s) start lexbuf }
  | "%{"
    { atom ((template_variable lexbuf) :: acc) start lexbuf }
  | "%"
    { atom (Template.add_text acc "%") start lexbuf }
  | ['\128'-'\255']
    { error lexbuf Atom.non_ascii_error_message }
  | ""
    { Template.token acc ~quoted:false ~start lexbuf }

and start_quoted_string = parse
  | "\\|"
    { Template.Buffer.new_block_string ();
      Template.Buffer.add_block_source "\"\\|";
      block_string_start With_escape_sequences lexbuf
    }
  | "\\>"
    { Template.Buffer.new_block_string ();
      Template.Buffer.add_block_source "\"\\>";
      block_string_start Raw lexbuf
    }
  | ""
    { quoted_string lexbuf }

and block_string_start kind = parse
  | newline as s
    { Lexing.new_line lexbuf;
      Template.Buffer.add_text s;
      Template.Buffer.end_block_line ~newline:s;
      block_string_after_newline lexbuf
    }
  | ' '
    { Template.Buffer.add_block_source " ";
      match kind with
      | With_escape_sequences -> block_string lexbuf
      | Raw -> raw_block_string lexbuf
    }
  | eof
    { Template.Buffer.get () }
  | _
    { error lexbuf "There must be at least one space after \"\\|"
    }

and block_string = parse
  | newline as s
    { Lexing.new_line lexbuf;
      Template.Buffer.add_text s;
      Template.Buffer.end_block_line ~newline:s;
      block_string_after_newline lexbuf
    }
  | '\\'
    { Template.Buffer.add_block_source "\\";
      let escape_sequence = escape_sequence lexbuf in
      (* The lexeme is now the one of the escape sequence *)
      let source = Lexing.lexeme lexbuf in
      match escape_sequence with
      | Newline ->
        Template.Buffer.end_block_line ~newline:source;
        block_string_after_newline lexbuf
      | Other ->
        Template.Buffer.add_block_source source;
        block_string lexbuf
    }
  | "%{" {
      let var = template_variable lexbuf in
      Template.Buffer.add_block_source "%{";
      Template.Buffer.add_block_source (Lexing.lexeme lexbuf);
      Template.Buffer.add_var var;
      block_string lexbuf
    }
  | block_text+ as s
    { Template.Buffer.add_block_source s;
      Template.Buffer.add_text s;
      block_string lexbuf
    }
  | _ as c
    { Template.Buffer.add_block_source_c c;
      Template.Buffer.add_text_c c;
      block_string lexbuf
    }
  | eof
    { Template.Buffer.get ()
    }

and block_string_after_newline = parse
  | blank* "\"\\|"
    { Template.Buffer.add_block_source "\"\\|";
      block_string_start With_escape_sequences lexbuf
    }
  | blank* "\"\\>"
    { Template.Buffer.add_block_source "\"\\>";
      block_string_start Raw lexbuf
    }
  | ""
    { Template.Buffer.get_block_string ()
    }

and raw_block_string = parse
  | newline as s
    { Lexing.new_line lexbuf;
      Template.Buffer.add_text s;
      Template.Buffer.end_block_line ~newline:s;
      block_string_after_newline lexbuf
    }
  | raw_block_text+ as s
    { Template.Buffer.add_block_source s;
      Template.Buffer.add_text s;
      raw_block_string lexbuf
    }
  | _ as c
    { Template.Buffer.add_block_source_c c;
      Template.Buffer.add_text_c c;
      raw_block_string lexbuf
    }
  | eof
    { Template.Buffer.get ()
    }

and quoted_string = parse
  | '"'
    { Template.Buffer.get () }
  | '\\'
    { match escape_sequence lexbuf with
      | Newline -> quoted_string_after_escaped_newline lexbuf
      | Other   -> quoted_string                       lexbuf
    }
  | "%{"
    { Template.Buffer.add_var (template_variable lexbuf);
      quoted_string lexbuf
    }
  | newline as s
    { Lexing.new_line lexbuf;
      Template.Buffer.add_text s;
      quoted_string lexbuf
    }
  | quoted_text+ as s
    { Template.Buffer.add_text s;
      quoted_string lexbuf
    }
  | _ as c
    { Template.Buffer.add_text_c c;
      quoted_string lexbuf
    }
  | eof
    { error lexbuf "unterminated quoted string"
    }

and escape_sequence = parse
  | newline
    { Lexing.new_line lexbuf;
      Newline }
  | '%'
    { Template.Buffer.add_text_c '%';
      Other
    }
  | ['\\' '\'' '"' 'n' 't' 'b' 'r'] as c
    { let c =
        match c with
        | 'n' -> '\n'
        | 'r' -> '\r'
        | 'b' -> '\b'
        | 't' -> '\t'
        | _   -> c
      in
      Template.Buffer.add_text_c c;
      Other
    }
  | (digit as c1) (digit as c2) (digit as c3)
    { let v = eval_decimal_escape c1 c2 c3 in
      if v > 255 then
        error lexbuf "escape sequence in quoted string out of range"
          ~delta:(-1);
      Template.Buffer.add_text_c (Char.chr v);
      Other
    }
  | digit digit digit
    { error lexbuf "escape sequence in quoted string out of range" ~delta:(-1);
    }
  | digit digit?
    { error lexbuf "unterminated decimal escape sequence" ~delta:(-1);
    }
  | 'x' (hexdigit as c1) (hexdigit as c2)
    { let v = eval_hex_escape c1 c2 in
      Template.Buffer.add_text_c (Char.chr v);
      Other
    }
  | 'x' hexdigit?
    { error lexbuf "unterminated hexadecimal escape sequence" ~delta:(-1);
    }
  | _
    { error lexbuf "unknown escape sequence" ~delta:(-1);
    }
  | eof
    { error lexbuf "unterminated escape sequence" ~delta:(-1);
    }

and quoted_string_after_escaped_newline = parse
  | [' ' '\t']*
    { quoted_string lexbuf }

and template_variable = parse
  | (varname_char+ as name) (':' ((':' | varname_char)* as payload))? '}'
    { let payload =
        match payload with
        | Some "" -> error lexbuf "payload after : in variable cannot be empty"
        | p -> p
      in
      let start = Lexing.lexeme_start_p lexbuf in
      (* -2 to account for the "%{" *)
      let start = { start with pos_cnum = start.pos_cnum - 2 } in
      let loc = Loc.create ~start ~stop:(Lexing.lexeme_end_p lexbuf) in
      Template.Part.Pform
        { loc ; name ; payload = Option.map ~f:Template.Pform.Payload.of_string payload }
  }
  | '}' | eof
    { error lexbuf "%{...} forms cannot be empty" }
  | (varname_char* as skip) (_ as other)
  | (varname_char+ ':' ((':' | varname_char)*) as skip) (_ as other)
  {
    error
      ~delta:(String.length skip)
      lexbuf
      (Printf.sprintf "The character %C is not allowed inside %%{...} forms" other)
  }

{
  let token ~with_comments lexbuf = token with_comments lexbuf
}
