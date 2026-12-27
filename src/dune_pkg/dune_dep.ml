open Import

let name = Package_name.of_string "dune"

let version =
  let major, minor = Dune_lang.Stanza.latest_version in
  Opam_package.Version.of_string @@ sprintf "%d.%d" major minor
;;

let package = Opam_package.create name version
let opam_file = Opam_manifest.create package
