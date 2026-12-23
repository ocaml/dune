include OpamUrl
open Stdune
include Dune_lang.Url

let rev t = t.hash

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
    [ Repr.field "transport" Repr.string ~get:(fun (t : t) -> t.transport)
    ; Repr.field "path" Repr.string ~get:(fun (t : t) -> t.path)
    ; Repr.field "hash" (Repr.option Repr.string) ~get:(fun (t : t) -> t.hash)
    ; Repr.field "backend" backend_repr ~get:(fun (t : t) -> t.backend)
    ]
;;

include (
  Repr.Poly (struct
    type nonrec t = t

    let repr = repr
  end) :
  sig
    val hash : t -> int
  end)

let is_version_control t =
  match t.backend with
  | #version_control -> true
  | _ -> false
;;

let is_local t = String.equal t.transport "file"
let is_supported_archive t = Option.is_some (Archive_driver.choose_for_filename t.path)

let classify url loc =
  match (url : t).backend with
  | `rsync when is_local url -> `Path (Path.of_string_allow_outside_workspace url.path)
  | `git -> `Git
  | `http when is_supported_archive url -> `Archive
  | `rsync | `http | `darcs | `hg ->
    User_error.raise
      ~loc
      ~hints:[ Pp.text "Specify either a file path or git repo via SSH/HTTPS" ]
      [ Pp.textf "Could not determine location of repository %s" @@ OpamUrl.to_string url
      ]
;;

include Comparable.Make (Dune_lang.Url)

let remote t ~loc rev_store = Rev_store.remote rev_store ~loc ~url:(OpamUrl.base_url t)

type resolve =
  | Resolved of Rev_store.Object.resolved
  | Unresolved of Rev_store.Object.t

let not_found ~loc t revision =
  Error
    (User_message.make
       ~loc
       [ Pp.textf "revision %S not found in %s" revision (base_url t) ])
;;

let fetch_failed ~loc ~git_output t obj =
  let git_output =
    List.map ~f:Pp.(Pp.verbatimf "git| %s")
    @@ List.concat
    @@ List.map ~f:(fun line -> String.split ~on:'\n' @@ String.trim line) git_output
  in
  Error
    (User_message.make ~loc
     @@ (Pp.textf
           "could not fetch revision %S from %s"
           (Rev_store.Object.to_hex obj)
           (base_url t)
         :: Pp.text ""
         :: git_output))
;;

let resolve t ~loc rev_store =
  let open Fiber.O in
  let remote = remote t ~loc rev_store in
  match
    match rev t with
    | None -> `Default_branch
    | Some revision ->
      (match Rev_store.Object.of_sha1 revision with
       | Some sha1 -> `Object sha1
       | None -> `Ref revision)
  with
  | `Default_branch ->
    Rev_store.Remote.default_branch remote
    >>| (function
     | Some s -> Ok (Resolved s)
     | None ->
       Error
         (User_message.make
            [ Pp.textf
                "no revision specified in %S and remote has no default branch"
                (to_string t)
            ]))
  | `Object obj -> Fiber.return (Ok (Unresolved obj))
  | `Ref revision ->
    Rev_store.resolve_revision rev_store remote ~revision
    >>| (function
     | None -> not_found ~loc t revision
     | Some o -> Ok (Resolved o))
;;

let fetch_revision t ~loc resolve rev_store =
  let remote = remote t ~loc rev_store in
  let open Fiber.O in
  match resolve with
  | Resolved o -> Rev_store.fetch_resolved rev_store remote o >>| Result.ok
  | Unresolved o ->
    Rev_store.fetch_object rev_store remote o
    >>| (function
     | Error git_output -> fetch_failed ~loc ~git_output t o
     | Ok rev -> Ok rev)
;;

let resolve_and_fetch_revision t ~loc rev_store =
  let open Fiber.O in
  resolve t ~loc rev_store
  >>= function
  | Error _ as error -> Fiber.return error
  | Ok resolved -> fetch_revision t ~loc resolved rev_store
;;

let set_rev (t : t) rev = { t with hash = Some (Rev_store.Object.to_hex rev) }
