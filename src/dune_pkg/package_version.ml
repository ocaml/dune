include Dune_lang.Package_version

let of_opam_package_version opam_version =
  Opam_package.Version.to_string opam_version |> of_string
;;

let to_opam_package_version t = to_string t |> Opam_package.Version.of_string
let dev = of_string "dev"
