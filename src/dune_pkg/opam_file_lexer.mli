module Kind : sig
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

val create : filename:string -> string -> t
val next : t -> unit
val rewind : t -> int -> unit
val lexeme : t -> string
val str_val : t -> string
val current_pos : t -> OpamParserTypes.FullPos.pos
val pos_of_offsets : t -> int -> int -> OpamParserTypes.FullPos.pos
val line_col_of_offset : t -> int -> int * int
