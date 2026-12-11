open Import

type line =
  | Header of string
  | Hunk of string
  | Context of string
  | Removed of string
  | Added of string
  | Note of string

val of_promotion : Dune_rpc.Private.Diagnostic.Promotion.t -> line list
val render : line list -> I.t
