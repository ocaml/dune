open Import

type t =
  { url : Loc.t * OpamUrl.t
  ; checksum : (Loc.t * Checksum.t) option
  ; subpath : Path.Local.t option
  }

let remove_locs { url = _loc, url; checksum; subpath } =
  { url = Loc.none, url
  ; checksum = Option.map checksum ~f:(fun (_loc, checksum) -> Loc.none, checksum)
  ; subpath
  }
;;

let equal
      { url = loc, url; checksum; subpath }
      { url = other_loc, other_url; checksum = other_checksum; subpath = other_subpath }
  =
  Loc.equal loc other_loc
  && OpamUrl.equal url other_url
  && Option.equal
       (fun (loc, checksum) (other_loc, other_checksum) ->
          Loc.equal loc other_loc && Checksum.equal checksum other_checksum)
       checksum
       other_checksum
  && Option.equal Path.Local.equal subpath other_subpath
;;

let hash { url; checksum; subpath } =
  Tuple.T3.hash
    (Tuple.T2.hash Loc.hash OpamUrl.hash)
    (Option.hash (Tuple.T2.hash Loc.hash Checksum.hash))
    (Option.hash Path.Local.hash)
    (url, checksum, subpath)
;;

let file_digest_url = OpamUrl.of_string "https://checksum.invalid"

let for_file_digest ({ url = loc, url; checksum } as t) =
  match checksum, url.backend with
  | Some _, `http -> { t with url = loc, file_digest_url }
  | _ -> t
;;

let fetch_archive_cached =
  let cache = Single_run_file_cache.create () in
  fun (url_loc, url) ->
    Single_run_file_cache.with_ cache ~key:(OpamUrl.to_string url) ~f:(fun target ->
      Fetch.fetch_without_checksum ~unpack:false ~target ~url:(url_loc, url))
;;

let archive_fetch_error url =
  Option.value
    ~default:
      (User_message.make
         [ Pp.textf "Failed to retrieve source archive from: %s" (OpamUrl.to_string url) ])
;;

let fetch_and_hash_archive_cached (url_loc, url) =
  let open Fiber.O in
  fetch_archive_cached (url_loc, url)
  >>| function
  | Ok target ->
    Some
      (match
         Result.try_with (fun () ->
           OpamHash.compute ~kind:`SHA256 (Path.to_string target))
       with
       | Ok checksum -> Checksum.of_opam_hash checksum
       | Error exn ->
         User_error.raise
           ~loc:url_loc
           [ Pp.textf "failed to fetch %s" (OpamUrl.to_string url); Exn.pp exn ])
  | Error message_opt ->
    User_warning.emit_message (archive_fetch_error url message_opt);
    None
;;

let compute_missing_checksum
      ({ url = url_loc, url; checksum; subpath = _ } as fetch)
      package_name
      ~pinned
  =
  let open Fiber.O in
  match checksum with
  | Some _ -> Fiber.return fetch
  | None when OpamUrl.is_local url || OpamUrl.is_version_control url -> Fiber.return fetch
  | None ->
    if
      not pinned
      (* No point in warning this about pinned packages. The user explicitly
          asked for the pins *)
    then
      User_message.print
        (User_message.make
           [ Pp.textf
               "Package %S has source archive which lacks a checksum."
               (Package_name.to_string package_name)
           ; Pp.textf
               "The source archive will be downloaded from: %s"
               (OpamUrl.to_string url)
           ; Pp.text "Dune will compute its own checksum for this source archive."
           ]);
    fetch_and_hash_archive_cached (url_loc, url)
    >>| Option.map ~f:(fun checksum ->
      { fetch with checksum = Some (Loc.none, checksum) })
    >>| Option.value ~default:fetch
;;

module Fields = struct
  let copy = "copy"
  let fetch = "fetch"
  let url = "url"
  let checksum = "checksum"
  let subpath = "subpath"
end

let subpath_of_string ~loc s =
  match Filename.concat Filename.current_dir_name s |> Path.Local.parse_string_result with
  | Ok subpath -> Option.some_if (not (Path.Local.is_root subpath)) subpath
  | Error `Outside_the_workspace ->
    User_error.raise ~loc [ Pp.textf "subpath %S points outside of the source" s ]
;;

let decode_fetch =
  let open Decoder in
  let+ url_loc, url = field Fields.url OpamUrl.decode_loc
  and+ checksum = field_o Fields.checksum (located string)
  and+ subpath = field Fields.subpath ~default:None (plain_string subpath_of_string) in
  let checksum =
    match checksum with
    | None -> None
    | Some ((loc, _) as checksum) ->
      let checksum = Checksum.of_string_user_error checksum |> User_error.ok_exn in
      Some (loc, checksum)
  in
  { url = url_loc, url; checksum; subpath }
;;

let external_copy (loc, path) =
  let path = Path.External.to_string path in
  let url : OpamUrl.t = { transport = "file"; path; hash = None; backend = `rsync } in
  { url = loc, url; checksum = None; subpath = None }
;;

let decode =
  let open Decoder in
  sum
    [ ( Fields.copy
      , located string
        >>| fun (loc, source) path ->
        let path =
          if Filename.is_relative source
          then Path.External.relative path source
          else Path.External.of_string source
        in
        external_copy (loc, path) )
    ; ( Fields.fetch
      , let+ fetch = fields decode_fetch in
        fun _ -> fetch )
    ]
;;

let encode_fetch_field { url = _loc, url; checksum; subpath } =
  let open Encoder in
  [ field Fields.url string (OpamUrl.to_string url)
  ; field_o Fields.checksum Checksum.encode (Option.map checksum ~f:snd)
  ; field_o Fields.subpath string (Option.map subpath ~f:Path.Local.to_string)
  ]
;;

let encode t =
  let open Encoder in
  named_record_fields Fields.fetch (encode_fetch_field t)
;;

let repr =
  let url_repr = Repr.view Repr.string ~to_:OpamUrl.to_string in
  Repr.record
    "source"
    [ Repr.field "url" url_repr ~get:(fun t -> snd t.url)
    ; Repr.field "checksum" (Repr.option Checksum.repr) ~get:(fun t ->
        Option.map t.checksum ~f:snd)
    ; Repr.field "subpath" (Repr.option Path.Local.repr) ~get:(fun t -> t.subpath)
    ]
;;

let to_dyn = Repr.to_dyn repr

let kind t =
  let _, url = t.url in
  if OpamUrl0.is_local url && url.backend = `rsync && Option.is_none t.subpath
  then `Directory_or_archive (Path.External.of_string url.path)
  else `Fetch
;;
