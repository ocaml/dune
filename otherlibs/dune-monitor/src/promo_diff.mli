open Import

type line =
  | Header of string
  | Hunk of string
  | Context of string
  | Removed of string
  | Added of string
  | Note of string

val diff_lines
  :  src_name:string
  -> dst_name:string
  -> string list
  -> string list
  -> line list

val of_promotion : Dune_rpc.Private.Diagnostic.Promotion.t -> line list
val render : line list -> I.t
