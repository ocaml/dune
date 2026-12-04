open Import
open Memo.O
module Entry = Install.Entry
module Dst = Entry.Dst

let resolve_dst ~loc ~(kind : Entry.Unexpanded.kind) paths section ~site dst =
  match Entry.resolve_dst paths section ~site dst, kind with
  | Ok path, _ -> Ok path
  | Error `Prefix_root, Source_tree -> Ok Path.Local.root
  | Error `Prefix_root, (File | Directory) ->
    Error
      (User_error.make
         ~loc
         [ Pp.textf
             "The destination path %s points to the installation prefix root."
             (String.maybe_quoted (Dst.to_string dst))
         ])
  | Error `Escapes_prefix, _ ->
    Error
      (User_error.make
         ~loc
         [ Pp.textf
             "The destination path %s escapes the installation prefix."
             (String.maybe_quoted (Dst.to_string dst))
         ])
;;

let make_with_site
      (section : Section_with_site.t)
      ~package
      ~loc
      ?dst
      get_section
      ~kind
      src
  =
  match section with
  | Section section ->
    let entry = Entry.Unexpanded.make section ?dst ~kind src in
    resolve_dst
      ~loc
      ~kind
      (Install.Paths.prefix_relative ~package)
      section
      ~site:None
      entry.dst
    |> Result.map ~f:(fun (_ : Path.Local.t) -> entry)
    |> Memo.return
  | Site { pkg; site; loc = site_loc } ->
    let+ site_section = get_section ~loc:site_loc ~pkg ~site in
    let (section : Section.t) =
      match (site_section : Section.t) with
      | Lib -> Lib_root
      | Libexec -> Libexec_root
      | Share -> Share_root
      | Etc | Doc ->
        User_error.raise [ Pp.textf "Can't have site in etc and doc for opam" ]
      | Lib_root
      | Libexec_root
      | Bin
      | Sbin
      | Toplevel
      | Share_root
      | Stublibs
      | Man
      | Misc -> site_section
    in
    let paths = Install.Paths.prefix_relative ~package:pkg in
    resolve_dst
      ~loc
      ~kind
      paths
      site_section
      ~site:(Some (Path.Local.of_string (Site.to_string site)))
      (Entry.adjust_dst' ~src ~dst ~section:site_section)
    |> Result.map ~f:(fun path ->
      let dst =
        Dst.explicit (Path.Local.reach path ~from:(Install.Paths.get paths section))
      in
      Entry.Unexpanded.make_with_dst section dst ~kind ~src)
;;

module Entry_with_site = struct
  type 'src t =
    { src : 'src
    ; dst : Dst.t
    ; section : Section_with_site.t
    }
end
