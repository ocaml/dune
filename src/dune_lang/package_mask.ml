open Import

type t =
  | Inside_package of Package_id.t
  | Forbidden_packages of Package_id.t Path.Local.Map.t

let key : t Univ_map.Key.t = Univ_map.Key.create ~name:"package-mask" Dyn.opaque
let decode () = Decoder.get key |> Decoder.map ~f:Option.value_exn

let package_env ~dir ~packages =
  let rec find dir =
    match Path.Local.Map.find packages dir with
    | Some s -> Some s
    | None ->
      (match Path.Local.parent dir with
       | None -> None
       | Some s -> find s)
  in
  match find dir with
  | Some p -> Inside_package p
  | None -> Forbidden_packages packages
;;

let decode_pkg : Package_id.t option Decoder.t =
  let open Decoder in
  Decoder.get key
  >>| function
  | None -> None
  | Some (Inside_package id) -> Some id
  | Some (Forbidden_packages _) -> None
;;
