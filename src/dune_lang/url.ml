(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2019 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file src/dune_lang/opam/LICENSE.*)
(*                                                                        *)
(**************************************************************************)

open Import

type version_control =
  [ `git
  | `darcs
  | `hg
  ]

type backend =
  [ `http
  | `rsync
  | version_control
  ]

type t =
  { transport : string
  ; path : string
  ; hash : string option
  ; backend : backend
  }

exception Parse_error of string

let parse_error s = raise (Parse_error s)

let back_to_forward =
  if Sys.win32
  then
    Stdlib.String.map (function
      | '\\' -> '/'
      | c -> c)
  else fun x -> x
;;

let real_path p =
  match
    try Some (Sys.is_directory p) with
    | Sys_error _ -> None
  with
  | None ->
    let rec resolve dir =
      if Sys.file_exists dir
      then Unix.realpath dir
      else (
        let parent = Filename.dirname dir in
        if String.equal dir parent
        then dir
        else Filename.concat (resolve parent) (Filename.basename dir))
    in
    let p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in
    resolve p
  | Some true -> Unix.realpath p
  | Some false ->
    let dir = Unix.realpath (Filename.dirname p) in
    (match Filename.basename p with
     | "." -> dir
     | base -> Filename.concat dir base)
;;

let split_url =
  let re =
    Re.(
      compile
      @@ whole_string
      @@ seq
           [ opt
             @@ seq
                  [ opt
                    @@ alt
                         [ seq [ group @@ rep @@ diff any (set "+:/?#\\"); char '+' ]
                         ; seq
                             [ group @@ alt [ str "git"; str "hg"; str "darcs" ]
                             ; str "://"
                             ]
                         ]
                  ; group @@ rep @@ diff any (set ":/?#\\")
                  ; str "://"
                  ]
           ; group
             @@ seq
                  [ non_greedy @@ rep @@ diff any (char '#')
                  ; opt @@ seq [ char '.'; group @@ rep1 @@ diff any (set "\\/.#") ]
                  ]
           ; opt @@ seq [ char '#'; group @@ rep any ]
           ])
  in
  fun u ->
    match Re.Group.all (Re.exec re u) with
    | [| _; vc1; vc2; transport; path; suffix; hash |] ->
      let opt = function
        | "" -> None
        | s -> Some s
      in
      let vc =
        match opt vc1 with
        | Some _ as vc -> vc
        | None -> opt vc2
      in
      vc, opt transport, path, opt suffix, opt hash
    | _ -> Code_error.raise "Url.split_url: unexpected regex group count" []
;;

let vc_of_string = function
  | "git" -> `git
  | "hg" -> `hg
  | "darcs" -> `darcs
  | vc -> parse_error (Printf.sprintf "unsupported version control system %s" vc)
;;

let string_of_vc = function
  | `git -> "git"
  | `darcs -> "darcs"
  | `hg -> "hg"
;;

let backend_of_string = function
  | "http" | "https" | "ftp" | "wget" | "curl" -> `http
  | "file" -> `rsync
  | "git" -> `git
  | "darcs" -> `darcs
  | "hg" -> `hg
  | "path" | "local" | "rsync" | "ssh" | "scp" | "sftp" -> `rsync
  | p -> parse_error (Printf.sprintf "unsupported protocol %s" p)
;;

let looks_like_ssh_path =
  let re =
    Re.(
      compile
      @@ whole_string
      @@ seq
           [ group @@ repn (diff any (set "/:?#\\")) 2 None
           ; char ':'
           ; opt @@ char '/'
           ; opt
             @@ group
             @@ seq
                  [ alt [ diff any digit; seq [ rep digit; compl [ digit; char '/' ] ] ]
                  ; rep any
                  ]
           ])
  in
  fun path ->
    try
      let sub = Re.exec re path in
      Some
        (Re.Group.get sub 1
         ^
         try "/" ^ Re.Group.get sub 2 with
         | Not_found -> "")
    with
    | Not_found -> None
;;

let parse ?backend ?(handle_suffix = true) s =
  let vc, transport, path, suffix, hash = split_url s in
  let backend =
    match backend with
    | Some b -> b
    | None ->
      (match vc with
       | Some vc -> vc_of_string vc
       | None ->
         let of_suffix ~default =
           if not handle_suffix
           then default
           else (
             match suffix with
             | Some sf ->
               (try vc_of_string sf with
                | Parse_error _ -> default)
             | None ->
               (match String.lsplit2 path ~on:'@' with
                | Some (user, _) ->
                  (try vc_of_string user with
                   | Parse_error _ -> default)
                | None -> default))
         in
         (match transport with
          | None -> of_suffix ~default:`rsync
          | Some tr ->
            (try vc_of_string tr with
             | Parse_error _ -> of_suffix ~default:(backend_of_string tr))))
  in
  let transport, path =
    match backend, transport, looks_like_ssh_path path with
    | `http, None, _ -> "http", path
    | _, (None | Some ("git" | "hg" | "darcs")), Some path -> "ssh", path
    | _, (None | Some ("hg" | "darcs")), None -> "file", real_path path |> back_to_forward
    | _, Some tr, _ -> tr, path
  in
  { transport; path; hash; backend }
;;

let of_string url = parse ~handle_suffix:false url

let to_string url =
  let hash =
    match url.hash with
    | Some h -> "#" ^ h
    | None -> ""
  in
  match url.backend with
  | #version_control as vc ->
    let vc = string_of_vc vc in
    if String.equal url.transport vc
    then Printf.sprintf "%s://%s%s" vc url.path hash
    else Printf.sprintf "%s+%s://%s%s" vc url.transport url.path hash
  | `rsync | `http -> Printf.sprintf "%s://%s%s" url.transport url.path hash
;;

let base_url url =
  match url.transport with
  | "" -> url.path
  | tr -> Printf.sprintf "%s://%s" tr url.path
;;

let basename =
  let re =
    Re.(
      compile
      @@ seq
           [ opt @@ seq [ rep any; char '/' ]
           ; group @@ rep1 (diff any (char '/'))
           ; rep @@ char '/'
           ])
  in
  fun t ->
    try Re.Group.get (Re.exec re t.path) 1 with
    | Not_found -> ""
;;

let backend_repr =
  Repr.variant
    "opam-url-backend"
    [ Repr.case0 "http" ~test:(function
        | `http -> true
        | _ -> false)
    ; Repr.case0 "rsync" ~test:(function
        | `rsync -> true
        | _ -> false)
    ; Repr.case0 "git" ~test:(function
        | `git -> true
        | _ -> false)
    ; Repr.case0 "hg" ~test:(function
        | `hg -> true
        | _ -> false)
    ; Repr.case0 "darcs" ~test:(function
        | `darcs -> true
        | _ -> false)
    ]
;;

let repr =
  Repr.record
    "opam-url"
    [ Repr.field "transport" Repr.string ~get:(fun t -> t.transport)
    ; Repr.field "path" Repr.string ~get:(fun t -> t.path)
    ; Repr.field "hash" (Repr.option Repr.string) ~get:(fun t -> t.hash)
    ; Repr.field "backend" backend_repr ~get:(fun t -> t.backend)
    ]
;;

let to_dyn t = Dyn.string (to_string t)

include (
  Repr.Poly (struct
    type nonrec t = t

    let repr = repr
  end) :
  sig
    val equal : t -> t -> bool
    val hash : t -> int
  end)

let decode_loc =
  let open Dune_sexp.Decoder in
  map_validate (located string) ~f:(fun (loc, s) ->
    match of_string s with
    | url -> Ok (loc, url)
    | exception Parse_error m ->
      Error (User_message.make [ Pp.text "invalid url "; Pp.text m ]))
;;
