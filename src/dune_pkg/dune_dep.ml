open Import

let name = Package_name.of_string "dune"

let version =
  let major, minor = Dune_lang.Stanza.latest_version in
  OpamPackage.Version.of_string @@ sprintf "%d.%d" major minor
;;

let package = OpamPackage.create name version
let opam_file = OpamFile.OPAM.create package
