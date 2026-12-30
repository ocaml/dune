(** Fast opam file lexer/parser producing [OpamParserTypes] and
    [OpamFile.OPAM.t] values without ocamlyacc or opam combinator overhead.

    {2 Known immaterial incompatibilities with upstream opam-file-format / OpamPp}

    - On syntax errors in files declaring [opam-version] > ["2.1"],
      upstream opam emits a synthetic [\[header; # {}\]] sentinel whose
      header positions accidentally include leading whitespace before the
      [opam-version] identifier and version string; this parser reports the
      exact token positions.
    - Upstream opam converts lexing errors occurring within the first three
      tokens into a generic ["Parse error"]; this parser preserves the specific
      lexer error message.
    - Inside strings, upstream opam's lexer calls [Lexing.new_line] after
      matching [\<eol><spaces>], shifting subsequent column numbers on that line
      left by the skipped indentation; this parser reports true column offsets
      from the newline.
    - Malformed, unknown, or duplicate fields in [parse_opam_file] are recorded
      in [OpamFile.OPAM.format_errors] (and valid fields are preserved) just as
      in upstream opam, though the exact error wording and order in
      [format_errors] may differ. *)

exception Parse_error of Stdune.Loc.t * string

val parse : filename:string -> string -> OpamParserTypes.opamfile
val parse_value : filename:string -> string -> OpamParserTypes.value
val parse_opam_file : contents:string -> filename:string -> OpamFile.OPAM.t

val parse_dot_config
  :  contents:string
  -> filename:string
  -> (Dune_lang.Package_variable_name.t * OpamFilter.variable_contents) list

val parse_local_path
  :  string
  -> (Stdune.Path.Local.t, [ `Absolute | `Escapes | `Root ]) result
