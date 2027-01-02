open Stdune

let with_color env =
  Env.update env ~var:Env.Var._OCAMLPARAM ~f:(function
    | None -> Some "color=always,_"
    | Some s -> Some ("color=always," ^ s))
;;

let caml_ld_library_path = Env.Var.of_string "CAML_LD_LIBRARY_PATH"
let ocamlpath_var = Env.Var.of_string "OCAMLPATH"
let ocamlfind_ignore_dups_in = Env.Var.of_string "OCAMLFIND_IGNORE_DUPS_IN"

let ocamlpath_sep =
  if Sys.cygwin
  then (* because that's what ocamlfind expects *)
    ';'
  else Bin.path_sep
;;
