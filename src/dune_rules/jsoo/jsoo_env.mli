open Import

val jsoo_env
  :  dir:Path.Build.t
  -> mode:Js_of_ocaml.Mode.t
  -> string list Action_builder.t Js_of_ocaml.Env.t Memo.t

val jsoo_enabled
  :  eval:(Blang.t -> bool Memo.t)
  -> dir:Path.Build.t
  -> in_context:Js_of_ocaml.In_context.t Js_of_ocaml.Mode.Pair.t
  -> mode:Js_of_ocaml.Mode.t
  -> bool Memo.t
