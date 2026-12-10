(** [lines] is the source text of each line, from the opening quote up to but
    excluding the line feed; only the formatter uses it, to print the block
    back verbatim. [parts] is the value: escapes decoded, pforms split out,
    line breaks included. [to_ast] turns it into a [Quoted_string] or
    [Template], which is what the rest of dune sees.

    [lines] cannot be rebuilt from [parts]: decoding loses raw vs escaped
    lines, [\n] vs a real newline, continuations and escape spelling. [parts]
    could only be rebuilt by re-lexing [lines], which would lose the pforms'
    locations in the original file. The lexer produces both in one pass. *)
type t =
  { lines : string list
  ; parts : Template.Part.t list
  }

val repr : t Repr.t
val to_ast : loc:Loc.t -> t -> Ast.t
