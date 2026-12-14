open Import
open Memo.O

let programs_for_which_we_prefer_opt_ext =
  [ "ocamlc"; "ocamldep"; "ocamlmklib"; "ocamlobjinfo"; "ocamlopt" ]
;;

let with_opt p = p ^ ".opt"

let candidates prog =
  let prog = Filename.to_string prog in
  let base = [ Filename.of_string_exn (Bin.add_exe prog) ] in
  if List.mem programs_for_which_we_prefer_opt_ext prog ~equal:String.equal
  then Filename.of_string_exn (Bin.add_exe (with_opt prog)) :: base
  else base
;;

let best_in_dir ~dir program =
  candidates program
  |> Memo.List.find_map ~f:(fun fn ->
    let path = Path.relative_fname dir fn in
    Fs_memo.file_exists (Path.as_outside_build_dir_exn path)
    >>| function
    | false -> None
    | true -> Some path)
;;

let which =
  let module Input = struct
    type t = Path.t list * Filename.t

    let equal = Tuple.T2.equal (List.equal Path.equal) Filename.equal
    let hash = Tuple.T2.hash (List.hash Path.hash) Filename.hash
    let to_dyn = Dyn.opaque
  end
  in
  let memo =
    Memo.create
      "which"
      ~input:(module Input)
      ~cutoff:(Option.equal Path.equal)
      (fun (path, program) ->
         Memo.List.find_map path ~f:(fun dir -> best_in_dir ~dir program))
  in
  fun ~path program -> Memo.exec memo (path, program)
;;
