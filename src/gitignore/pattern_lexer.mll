{
open Stdune

module Rule = struct
  type t =
    { negated : bool
    ; dir_only : bool
    ; anchored : bool
    ; pattern : string
    }

  let repr =
    Repr.record
      "gitignore-rule"
      [ Repr.field "negated" Repr.bool ~get:(fun t -> t.negated)
      ; Repr.field "dir_only" Repr.bool ~get:(fun t -> t.dir_only)
      ; Repr.field "anchored" Repr.bool ~get:(fun t -> t.anchored)
      ; Repr.field "pattern" Repr.string ~get:(fun t -> t.pattern)
      ]
  ;;

  let equal a b =
    Bool.equal a.negated b.negated
    && Bool.equal a.dir_only b.dir_only
    && Bool.equal a.anchored b.anchored
    && String.equal a.pattern b.pattern
  ;;
end

module Segment = struct
  type t =
    | Double_star
    | Re of Re.t
end

(* Strict ASCII/C-locale POSIX classes matching git's wildmatch.c *)
module Ascii_class = struct
  let digit = Re.rg '0' '9'
  let upper = Re.rg 'A' 'Z'
  let lower = Re.rg 'a' 'z'
  let alpha = Re.alt [ upper; lower ]
  let alnum = Re.alt [ alpha; digit ]
  let blank = Re.set " \t"
  let cntrl = Re.alt [ Re.rg '\000' '\031'; Re.char '\127' ]
  let graph = Re.rg '\033' '\126'
  let print = Re.rg '\032' '\126'

  let punct =
    Re.alt
      [ Re.rg '\033' '\047'
      ; Re.rg '\058' '\064'
      ; Re.rg '\091' '\096'
      ; Re.rg '\123' '\126'
      ]
  ;;

  let space = Re.set " \t\n\011\012\r"
  let xdigit = Re.alt [ digit; Re.rg 'A' 'F'; Re.rg 'a' 'f' ]

  let of_name = function
    | "alnum" -> Some alnum
    | "alpha" -> Some alpha
    | "blank" -> Some blank
    | "cntrl" -> Some cntrl
    | "digit" -> Some digit
    | "graph" -> Some graph
    | "lower" -> Some lower
    | "print" -> Some print
    | "punct" -> Some punct
    | "space" -> Some space
    | "upper" -> Some upper
    | "xdigit" -> Some xdigit
    | _ -> None
  ;;
end

let not_slash = Re.compl [ Re.char '/' ]
let range c1 c2 = if Char.code c1 <= Char.code c2 then Re.rg c1 c2 else Re.char c1

let seq_rev = function
  | [ r ] -> r
  | rs -> Re.seq (List.rev rs)
;;

let push_stars stars acc =
  if String.length stars >= 2
  then (
    match acc with
    | Segment.Double_star :: _ -> acc
    | _ -> Segment.Double_star :: acc)
  else Segment.Re (Re.rep1 not_slash) :: acc
;;

let classify_pattern raw =
  let dir_only, s =
    match String.drop_suffix raw ~suffix:"/" with
    | Some s -> true, s
    | None -> false, raw
  in
  if String.is_empty s
  then None
  else (
    let anchored, pattern =
      if String.contains s '/'
      then true, Option.value (String.drop_prefix s ~prefix:"/") ~default:s
      else false, s
    in
    if String.is_empty pattern then None else Some (dir_only, anchored, pattern))
;;
}

rule file = parse
  | "\xef\xbb\xbf" { lines [] lexbuf }
  | ""             { lines [] lexbuf }

and lines acc = parse
  | eof { List.rev acc }
  | '#' [^ '\n']* ('\n' | eof) { lines acc lexbuf }
  | '!'
    { let raw = line_content (Buffer.create 32) "" lexbuf in
      let acc = if String.is_empty raw then acc else (true, raw) :: acc in
      lines acc lexbuf }
  | ""
    { let raw = line_content (Buffer.create 32) "" lexbuf in
      let acc = if String.is_empty raw then acc else (false, raw) :: acc in
      lines acc lexbuf }

and line_content buf spaces = parse
  | '\r'? ('\n' | eof) { Buffer.contents buf }
  | ' '+ as sp { line_content buf (spaces ^ sp) lexbuf }
  | ('\\' [^ '\n' '\r'] | [^ '\n' '\r' ' ' '\\'])+ as s
    { Buffer.add_string buf spaces;
      Buffer.add_string buf s;
      line_content buf "" lexbuf }
  | '\\' '\r'? ('\n' | eof)
    { Buffer.add_string buf spaces;
      Buffer.add_char buf '\\';
      Buffer.contents buf }

and segments_start acc = parse
  | eof | '/' | "\\/" { None }
  | ('*'+ as s) ('/' | "\\/")
    { segments_start (push_stars s acc) lexbuf }
  | ('*'+ as s) eof
    { Some (List.rev (push_stars s acc)) }
  | ""
    { segments_rest [] acc lexbuf }

and segments_rest cur acc = parse
  | '/' | "\\/"
    { segments_start (Segment.Re (seq_rev cur) :: acc) lexbuf }
  | eof
    { Some (List.rev (Segment.Re (seq_rev cur) :: acc)) }
  | '*'+
    { segments_rest (Re.rep not_slash :: cur) acc lexbuf }
  | '?'
    { segments_rest (not_slash :: cur) acc lexbuf }
  | '\\' (_ as c)
    { segments_rest (Re.char c :: cur) acc lexbuf }
  | '\\' eof
    { None }
  | '['
    { match bracket_start lexbuf with
      | None -> None
      | Some cset -> segments_rest (cset :: cur) acc lexbuf }
  | [^ '/' '\\' '*' '?' '[']+ as s
    { segments_rest (Re.str s :: cur) acc lexbuf }

and bracket_start = parse
  | '!' | '^' { bracket_item true true [] lexbuf }
  | ""        { bracket_item true false [] lexbuf }

and bracket_item first invert acc = parse
  | eof { None }
  | ']'
    { if first
      then bracket_after_char invert ']' acc lexbuf
      else (
        let cset =
          if invert
          then Re.compl (Re.char '/' :: acc)
          else Re.diff (Re.alt acc) (Re.char '/')
        in
        Some cset) }
  | "[:" ([^ ':' ']']* as name) ":]"
    { match Ascii_class.of_name name with
      | None -> None
      | Some cls -> bracket_item false invert (cls :: acc) lexbuf }
  | '\\' (_ as c)
    { bracket_after_char invert c acc lexbuf }
  | '\\' eof
    { None }
  | _ as c
    { bracket_after_char invert c acc lexbuf }

and bracket_after_char invert c1 acc = parse
  | '-' '\\' (_ as c2)
    { bracket_item false invert (range c1 c2 :: acc) lexbuf }
  | '-' '\\' eof
    { None }
  | '-' ([^ ']'] as c2)
    { bracket_item false invert (range c1 c2 :: acc) lexbuf }
  | ""
    { bracket_item false invert (Re.char c1 :: acc) lexbuf }

{
let parse contents =
  file (Lexing.from_string contents)
  |> List.filter_map ~f:(fun (negated, raw) ->
    match classify_pattern raw with
    | None -> None
    | Some (dir_only, anchored, pattern) ->
      Option.map (segments_start [] (Lexing.from_string pattern)) ~f:(fun segments ->
        { Rule.negated; dir_only; anchored; pattern }, segments))
;;
}
