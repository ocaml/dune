open Import

(* The path after the man section mangling done by opam-installer. This roughly
   follows [add_man_section_dir] in [src/format/opamFile.ml] in opam. *)
module Dst : sig
  type t

  val to_string : t -> string
  val local : t -> Path.Local.t
  val append_local : t -> Path.Local.t -> t
  val prepend_local : Path.Local.t -> t -> t
  val to_install_file : t -> src_basename:string -> section:Section.t -> string option
  val of_install_file : string option -> src_basename:string -> section:Section.t -> t

  (* CR-someday rgrinberg: get rid of this function *)
  val explicit : string -> t
  val maybe_add_exe : t -> t
  val compare : t -> t -> Ordering.t
  val infer : src_basename:string -> Section.t -> t

  include Dune_lang.Conv.S with type t := t

  val to_dyn : t -> Dyn.t
  val install_path : Path.t Paths.t -> Section.t -> t -> Path.t
end = struct
  type t = string

  let to_string t = t
  let local t = Path.Local.of_string t
  let append_local t l = Filename.concat t (Path.Local.to_string l)
  let prepend_local l t = Path.Local.to_string (Path.Local.relative l t)
  let explicit s = s
  let maybe_add_exe t = Bin.add_exe t
  let compare = String.compare

  let man_subdir s =
    let s =
      match String.drop_suffix ~suffix:".gz" s with
      | Some s -> s
      | None -> s
    in
    match String.rsplit2 ~on:'.' s with
    | None -> None
    | Some (_, "") -> None
    | Some (_, r) ->
      (match r.[0] with
       | '1' .. '8' as c -> Some (sprintf "man%c" c)
       | _ -> None)
  ;;

  let infer ~src_basename:p section =
    match section with
    | Section.Man ->
      (match man_subdir p with
       | Some subdir -> Filename.concat subdir p
       | None -> p)
    | _ -> p
  ;;

  let of_install_file t ~src_basename ~section =
    match t with
    | None -> infer ~src_basename section
    | Some s -> s
  ;;

  let to_install_file t ~src_basename ~section =
    match t with
    | s ->
      let s' = infer ~src_basename section in
      if String.equal s s' then None else Some s
  ;;

  let decode = Dune_sexp.Decoder.string
  let encode = Dune_sexp.Encoder.string
  let to_dyn = Dyn.string
  let install_path t section p = Path.relative (Paths.get t section) (to_string p)
end

type ('src, 'kind) t =
  { src : 'src
  ; kind : 'kind
  ; dst : Dst.t
  ; section : Section.t
  ; optional : bool
  }

let has_extension filename ext =
  let extension =
    Stdlib.Filename.extension filename |> Filename.Extension.Or_empty.of_string_exn
  in
  Filename.Extension.Or_empty.check extension ext
;;

let map_dst t ~f = { t with dst = f t.dst }

let to_dyn =
  fun dyn_of_kind f { src; kind; dst; section; optional } ->
  let open Dyn in
  record
    [ "src", f src
    ; "kind", dyn_of_kind kind
    ; "dst", Dst.to_dyn dst
    ; "section", Section.to_dyn section
    ; "optional", Dyn.bool optional
    ]
;;

let adjust_dst_gen =
  let error (source_pform : Dune_lang.Template.Pform.t) =
    User_error.raise
      ~loc:source_pform.loc
      [ Pp.textf
          "Because this file is installed in the 'bin' section, you cannot use the %s %s \
           in its basename."
          (Dune_lang.Template.Pform.describe_kind source_pform)
          (Dune_lang.Template.Pform.describe source_pform)
      ]
  in
  fun ~(src_suffix : String_with_vars.known_suffix) ~dst ~section ->
    match dst with
    | Some dst' when has_extension dst' Filename.Extension.exe -> Dst.explicit dst'
    | _ ->
      let dst =
        match dst with
        | None ->
          let src_basename =
            match src_suffix with
            | Full s -> Filename.basename s
            | Partial { source_pform; suffix } ->
              (match String.rsplit2 ~on:'/' suffix with
               | Some (_, basename) -> basename
               | None -> error source_pform)
          in
          Dst.infer ~src_basename section
        | Some dst -> Dst.explicit dst
      in
      let is_executable =
        let has_ext ext =
          match src_suffix with
          | Full s -> String.ends_with ~suffix:ext s
          | Partial { source_pform; suffix } ->
            if String.ends_with ~suffix:ext suffix
            then true
            else if String.ends_with ~suffix ext
            then error source_pform
            else false
        in
        has_ext ".exe" || has_ext ".bc"
      in
      let dst_has_exe = has_extension (Dst.to_string dst) Filename.Extension.exe in
      if Sys.win32 && is_executable && not dst_has_exe
      then
        Dst.explicit
          (Dst.to_string dst ^ Filename.Extension.to_string Filename.Extension.exe)
      else dst
;;

let adjust_dst ~src ~dst ~section =
  adjust_dst_gen ~src_suffix:(String_with_vars.known_suffix src) ~dst ~section
;;

let adjust_dst' ~src ~dst ~section =
  adjust_dst_gen ~src_suffix:(Full (Path.to_string (Path.build src))) ~dst ~section
;;

let compare_entry
      (type a)
      (type b)
      (compare_src : a -> a -> Ordering.t)
      (compare_kind : b -> b -> Ordering.t)
      { optional; src; dst; section; kind }
      t
  =
  match Section.compare section t.section with
  | (Lt | Gt) as ordering -> ordering
  | Eq ->
    (match Dst.compare dst t.dst with
     | (Lt | Gt) as ordering -> ordering
     | Eq ->
       (match compare_src src t.src with
        | (Lt | Gt) as ordering -> ordering
        | Eq ->
          (match Bool.compare optional t.optional with
           | (Lt | Gt) as ordering -> ordering
           | Eq -> compare_kind kind t.kind)))
;;

let relative_installed_path t ~paths = Dst.install_path paths t.section t.dst

let resolve_dst paths section ~site dst =
  let dir =
    let section_dir = Paths.get paths section in
    match site with
    | None -> section_dir
    | Some site -> Path.Local.append section_dir site
  in
  match Path.Local.relative_result dir (Dst.to_string dst) with
  | Error `Outside_the_workspace -> Error `Escapes_prefix
  | Ok path -> if Path.Local.is_root path then Error `Prefix_root else Ok path
;;

let resolved_dst_exn t ~paths =
  match resolve_dst paths t.section ~site:None t.dst with
  | Ok path -> path
  | Error `Prefix_root -> Path.Local.root
  | Error `Escapes_prefix ->
    Code_error.raise
      "install destination escapes the installation prefix"
      [ "section", Section.to_dyn t.section; "dst", Dst.to_dyn t.dst ]
;;

module Expanded = struct
  type kind =
    | File
    | Directory

  let repr_kind =
    Repr.variant
      "kind"
      [ Repr.case0 "Directory" ~test:(function
          | Directory -> true
          | _ -> false)
      ; Repr.case0 "File" ~test:(function
          | File -> true
          | _ -> false)
      ]
  ;;

  include Repr.Poly (struct
      type t = kind

      let repr = repr_kind
    end)

  let compare_kind = compare

  type nonrec 'src t = ('src, kind) t

  let set_src t src = { t with src }

  let add_install_prefix t ~paths ~prefix =
    let opam_will_install_in_this_dir = Paths.get paths t.section in
    let i_want_to_install_the_file_as =
      resolved_dst_exn t ~paths |> Path.Local.append prefix
    in
    let dst =
      Path.Local.reach i_want_to_install_the_file_as ~from:opam_will_install_in_this_dir
    in
    { t with dst = Dst.explicit dst }
  ;;

  let of_install_file ~optional ~src ~dst ~section =
    { src
    ; section
    ; dst =
        Dst.of_install_file
          ~section
          ~src_basename:(Path.basename src |> Filename.to_string)
          dst
    ; kind = File
    ; optional
    }
  ;;

  let group entries =
    List.map entries ~f:(fun (entry : _ t) -> entry.section, entry)
    |> Section.Map.of_list_multi
  ;;

  let gen_install_file entries =
    let buf = Buffer.create 4096 in
    let pr fmt = Printf.bprintf buf (fmt ^^ "\n") in
    Section.Map.iteri (group entries) ~f:(fun section entries ->
      pr "%s: [" (Section.to_string section);
      List.sort ~compare:(compare_entry Path.compare compare_kind) entries
      |> List.iter ~f:(fun (e : Path.t t) ->
        let src = Path.to_string e.src in
        match
          Dst.to_install_file
            ~src_basename:(Path.basename e.src |> Filename.to_string)
            ~section:e.section
            e.dst
        with
        | None -> pr "  %S" src
        | Some dst -> pr "  %S {%S}" src dst);
      pr "]");
    Buffer.contents buf
  ;;

  let load_install_file path local =
    let open OpamParserTypes.FullPos in
    let file = Io.with_lexbuf_from_file path ~f:Dune_pkg.Opam_file.parse in
    let fail { filename = pos_fname; start; stop } msg =
      let position_of_loc (pos_lnum, pos_cnum) =
        { Lexing.pos_fname; pos_lnum; pos_bol = 0; pos_cnum }
      in
      let start = position_of_loc start in
      let stop = position_of_loc stop in
      let loc = Loc.create ~start ~stop in
      User_error.raise ~loc [ Pp.text msg ]
    in
    List.concat_map file.file_contents ~f:(function
      | { pelem = Variable (section, files); pos } ->
        (match Section.of_string section.pelem with
         | None -> fail pos "Unknown install section"
         | Some section ->
           (match files with
            | { pelem = List l; _ } ->
              let install_file src dst =
                let optional, src =
                  match String.drop_prefix src ~prefix:"?" with
                  | None -> false, src
                  | Some src -> true, src
                in
                let src =
                  if Filename.is_relative src
                  then local (Path.Local.of_string src)
                  else Path.external_ (Path.External.of_string src)
                in
                of_install_file ~optional ~src ~dst ~section
              in
              List.map l.pelem ~f:(function
                | { pelem = String src; _ } -> install_file src None
                | { pelem =
                      Option
                        ( { pelem = String src; _ }
                        , { pelem = [ { pelem = String dst; _ } ]; _ } )
                  ; _
                  } -> install_file src (Some dst)
                | { pelem = _; pos } -> fail pos "Invalid value in .install file")
            | { pelem = _; pos } -> fail pos "Invalid value for install section"))
      | { pelem = Section _; pos } -> fail pos "Sections are not allowed in .install file")
  ;;
end

module Unexpanded = struct
  type kind =
    | File
    | Directory
    | Source_tree

  let repr_kind =
    Repr.variant
      "kind"
      [ Repr.case0 "File" ~test:(function
          | File -> true
          | _ -> false)
      ; Repr.case0 "Directory" ~test:(function
          | Directory -> true
          | _ -> false)
      ; Repr.case0 "Source_tree" ~test:(function
          | Source_tree -> true
          | _ -> false)
      ]
  ;;

  include Repr.Poly (struct
      type t = kind

      let repr = repr_kind
    end)

  let compare_kind = compare

  type nonrec t = (Path.Build.t, kind) t

  let dyn_of_kind = Repr.to_dyn repr_kind
  let to_dyn f t = to_dyn dyn_of_kind f t

  let make section ?dst ~kind src =
    let dst = adjust_dst' ~src ~dst ~section in
    { optional = false; src; dst; section; kind }
  ;;

  let make_with_dst section dst ~kind ~src = { optional = false; src; dst; section; kind }

  let expand : t -> Path.Build.t Expanded.t =
    fun t ->
    let kind =
      match t.kind with
      | File | Source_tree -> Expanded.File
      | Directory -> Expanded.Directory
    in
    { t with kind }
  ;;

  let compare a b = compare_entry Path.Build.compare compare_kind a b
end

module Sourced = struct
  type source =
    | User of Loc.t
    | Dune

  type nonrec 'entry t =
    { source : source
    ; entry : 'entry
    }

  let create ?loc entry =
    { source =
        (match loc with
         | None -> Dune
         | Some loc -> User loc)
    ; entry
    }
  ;;

  let to_dyn =
    let source_to_dyn = function
      | Dune -> Dyn.variant "Dune" []
      | User loc -> Dyn.variant "User" [ Loc.to_dyn loc ]
    in
    fun f { source; entry } ->
      let open Dyn in
      Record [ "source", source_to_dyn source; "entry", f Path.Build.to_dyn entry ]
  ;;

  module Unexpanded = struct
    type nonrec t = Unexpanded.t t

    let create = create
    let to_dyn t = to_dyn Unexpanded.to_dyn t
  end

  module Expanded = struct
    type nonrec t = Path.Build.t Expanded.t t
  end
end
