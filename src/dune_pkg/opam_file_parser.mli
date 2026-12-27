(** Fast opam file lexer/parser producing [Opam_syntax] and
    [Opam_manifest.t] values without ocamlyacc or [OpamPp] combinator overhead.

    {2 Known immaterial incompatibilities with [OpamBaseParser] / [OpamPp]}

    - On syntax errors in files declaring [opam-version] > ["2.1"],
      [OpamBaseParser] emits a synthetic [\[header; # {}\]] sentinel whose
      header positions accidentally include leading whitespace before the
      [opam-version] identifier and version string; this parser reports the
      exact token positions.
    - [OpamBaseParser.main] converts lexing errors occurring within the first
      three tokens into a generic ["Parse error"]; this parser preserves the
      specific lexer error message.
    - Inside strings, [OpamLexer] calls [Lexing.new_line] after matching
      [\<eol><spaces>], shifting subsequent column numbers on that line left by
      the skipped indentation; this parser reports true column offsets from the
      newline.
    - Malformed, unknown, or duplicate fields in [parse_opam_file] are recorded
      in [Opam_manifest.format_errors] (and valid fields are preserved) just as
      in [OpamPp], but the exact error wording/order in [format_errors] and the
      private [URL.errors] field may differ. *)

exception Parse_error of Stdune.Loc.t * string

val parse : filename:string -> string -> Opam_syntax.opamfile
val parse_value : filename:string -> string -> Opam_syntax.value
val parse_opam_file : contents:string -> filename:string -> Opam_manifest.t

val parse_dot_config
  :  contents:string
  -> filename:string
  -> (Dune_lang.Package_variable_name.t * Opam_filter.variable_contents) list
