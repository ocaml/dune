{
  (* raise when the format is unrecognized *)
  exception Unknown_format

  type lines =
    | Single of int
    | Range of int * int

  type code =
    { code : int
    ; name : string
    }

  type source =
    | Code of code
    | Alert of string

  type severity =
    | Error of source option
    | Warning of code
    | Alert of { name : string ; source : string }

  type loc =
    { chars : (int * int) option
    ; lines : lines
    ; path : string
    }

  type line = { indent : int ; contents : string }

  type token =
    | Loc of { indent : int ; loc : loc ; message : string }
    | Line of line
    | Eof

  let parse_range s =
    match String.split_on_char '-' s with
    | [x; y] ->
      (match int_of_string_opt x, int_of_string_opt y with
       | Some x, Some y -> Some (x, y)
       | _ -> None)
    | _ -> None
}

let blank = [' ' '\t' '\r']*

let newline = '\n'

let quoted_string = '"' [^ '"']+ '"'

let digits = ['0' - '9']+

let range = digits "-" digits

let any = _ *

let alert_name = ['a' - 'z'] ['A' - 'Z' 'a' - 'z' '0' - '9' '_']*

rule skip_excerpt_head = parse
  | blank digits " | " [^ '\n']* [ '.' ]* "\n"?
    { `Continue }
  | eof { `Stop }
  | "" { `Stop }

and skip_excerpt_tail = parse 
  | "..." '\r'? '\n'? { `Continue }
  | blank digits " | " [^ '\n']* "\n"?
    { `Continue }
  | blank '^'+ blank "\n"?
    { `Continue }
  | eof { `Stop }
  | "" { `Stop }

and severity = parse
  | "Error:"
    (blank any as rest)
    { Some (Error None, rest) }
  | "Warning" blank (digits as code) blank "[" ([^ ']']+ as name) "]:"
    (blank any as rest)
    { match int_of_string_opt code with
      | None -> None
      | Some code -> Some (Warning { code ; name }, rest)
    }
  | "Error" blank
    "(warning" blank (digits as code) blank "[" ([^ ']']+ as name) "]):"
    (blank any as rest)
    { match int_of_string_opt code with
      | None -> None
      | Some code -> Some (Error (Some (Code { code ; name })), rest)
    }
  | "Alert " blank (alert_name as name) ":" blank (any as source)
    {  Some (Alert { name ; source }, "")
    }
  | (("Error" | "Warning") as kind) " (alert " ([^ ')']+ as alert) "):"
    (blank any as rest)
    { let res =
        match kind with
        | "Error" -> Error (Some (Alert alert))
        | "Warning" -> Alert { name = alert ; source = "" }
        | _ -> assert false
      in
      Some (res, rest)
    }
  | "" { None }

and line = parse
  | (blank as prefix) ([^ '\n']* as contents) blank newline?
    { Line { indent = String.length prefix ; contents }
    }
  | eof { Eof }

and token = parse
  | (blank as indent) "File \"" ([^ '"']* as path) "\", " blank
    (("line " (digits as line_num) | "lines " (range as lines)))
    ("," blank "characters" blank (range as chars))?
    ":" blank ([^ '\n']* as message) newline?
    { let lines =
        match line_num, lines with
        | Some l, None ->
          (match int_of_string_opt l with
           | Some l -> Some (Single l)
           | None -> None)
        | None, Some range ->
          (match parse_range range with
           | Some (start, finish) -> Some (Range (start, finish))
           | None -> None)
        | None, None
        | Some _, Some _ -> None
      in
      let chars =
        match chars with
        | None -> Some None
        | Some chars ->
          (match parse_range chars with
           | Some (start, finish) -> Some (Some (start, finish))
           | None -> None)
      in
      match lines, chars with
      | Some lines, Some chars ->
        let indent = String.length indent in
        let loc = { lines ; path ; chars } in
        Loc { loc ; indent ; message }
      | _ ->
        lexbuf.lex_curr_pos <- lexbuf.lex_start_pos;
        line lexbuf
    }
  | eof { Eof }
  | "" { line lexbuf }
