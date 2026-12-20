open Import

module Host = struct
  type user_repo =
    { user : string
    ; repo : string
    }

  type gitlab_repo =
    | User_repo of user_repo
    | Org_repo of
        { org : string
        ; proj : string
        ; repo : string
        }

  type t =
    | Github of user_repo
    | Bitbucket of user_repo
    | Gitlab of gitlab_repo
    | Sourcehut of user_repo
    | Codeberg of user_repo
    | Tangled of user_repo

  let kind_string = function
    | Github _ -> "github"
    | Bitbucket _ -> "bitbucket"
    | Gitlab _ -> "gitlab"
    | Sourcehut _ -> "sourcehut"
    | Codeberg _ -> "codeberg"
    | Tangled _ -> "tangled"
  ;;

  let dyn_of_user_repo kind { user; repo } =
    let open Dyn in
    record [ "kind", kind; "user", string user; "repo", string repo ]
  ;;

  let dyn_of_gitlab_repo kind repo =
    match repo with
    | User_repo user_repo -> dyn_of_user_repo kind user_repo
    | Org_repo { org; proj; repo } ->
      let open Dyn in
      record [ "kind", kind; "org", string org; "proj", string proj; "repo", string repo ]
  ;;

  let to_dyn repo =
    let kind = Dyn.string (kind_string repo) in
    match repo with
    | Gitlab gitlab_repo -> dyn_of_gitlab_repo kind gitlab_repo
    | Github user_repo
    | Bitbucket user_repo
    | Sourcehut user_repo
    | Codeberg user_repo
    | Tangled user_repo -> dyn_of_user_repo kind user_repo
  ;;

  let host_of_repo = function
    | Github _ -> "github.com"
    | Bitbucket _ -> "bitbucket.org"
    | Gitlab _ -> "gitlab.com"
    | Sourcehut _ -> "sr.ht"
    | Codeberg _ -> "codeberg.org"
    | Tangled _ -> "tangled.org"
  ;;

  let base_uri repo =
    let host = host_of_repo repo in
    match repo with
    | Gitlab (Org_repo { org; proj; repo }) -> sprintf "%s/%s/%s/%s" host org proj repo
    | Sourcehut { user; repo } -> sprintf "%s/~%s/%s" host user repo
    | Github { user; repo }
    | Bitbucket { user; repo }
    | Tangled { user; repo }
    | Gitlab (User_repo { user; repo })
    | Codeberg { user; repo } -> sprintf "%s/%s/%s" host user repo
  ;;

  let add_https s = "https://" ^ s
  let homepage t = add_https (base_uri t)

  let bug_reports = function
    | Github _ as repo -> homepage repo ^ "/issues"
    | Bitbucket _ as repo -> homepage repo ^ "/issues"
    | Gitlab _ as repo -> homepage repo ^ "/-/issues"
    | Sourcehut _ as repo -> add_https ("todo." ^ base_uri repo)
    | Codeberg _ as repo -> homepage repo ^ "/issues"
    | Tangled _ as repo -> homepage repo ^ "/issues"
  ;;

  let enum =
    let user_repo_decoder ~since name_cased make =
      let open Decoder in
      let* t =
        plain_string (fun ~loc str ->
          match String.split ~on:'/' str with
          | [ user; repo ] -> make { user; repo }
          | [ _; _; _ ] ->
            User_error.raise
              ~loc
              ~hints:
                [ Pp.textf "The provided form '%s' is specific to GitLab projects" str ]
              [ Pp.textf "%s repository must be of form user/repo" name_cased ]
          | _ ->
            User_error.raise
              ~loc
              [ Pp.textf "%s repository must be of form user/repo" name_cased ])
      in
      let+ () =
        match since with
        | None -> return ()
        | Some (v, what) -> Syntax.since ~what Stanza.syntax v
      in
      t
    in
    let gitlab_decoder =
      let open Decoder in
      let* t, (v, what) =
        plain_string (fun ~loc str ->
          match String.split ~on:'/' str with
          | [ user; repo ] -> Gitlab (User_repo { user; repo }), ((2, 8), "Gitlab")
          | [ org; proj; repo ] ->
            Gitlab (Org_repo { org; proj; repo }), ((3, 17), "GitLab organization repo")
          | _ ->
            User_error.raise
              ~loc
              [ Pp.text "GitLab repository must be of form user/repo or org/proj/repo" ])
      in
      let+ () = Syntax.since ~what Stanza.syntax v in
      t
    in
    [ "github", user_repo_decoder ~since:None "GitHub" (fun r -> Github r)
    ; ( "bitbucket"
      , user_repo_decoder
          ~since:(Some ((2, 8), "Bitbucket"))
          "Bitbucket"
          (fun r -> Bitbucket r) )
    ; ( "sourcehut"
      , user_repo_decoder
          ~since:(Some ((3, 1), "Sourcehut"))
          "SourceHut"
          (fun r -> Sourcehut r) )
    ; ( "codeberg"
      , user_repo_decoder
          ~since:(Some ((3, 17), "Codeberg"))
          "Codeberg"
          (fun r -> Codeberg r) )
    ; ( "tangled"
      , user_repo_decoder
          ~since:(Some ((3, 21), "Tangled"))
          "Tangled"
          (fun r -> Tangled r) )
    ; "gitlab", gitlab_decoder
    ]
  ;;

  let encode repo =
    let path =
      match repo with
      | Gitlab (Org_repo { org; proj; repo }) -> sprintf "%s/%s/%s" org proj repo
      | Github { user; repo }
      | Bitbucket { user; repo }
      | Gitlab (User_repo { user; repo })
      | Sourcehut { user; repo }
      | Tangled { user; repo }
      | Codeberg { user; repo } -> sprintf "%s/%s" user repo
    in
    let open Encoder in
    let forge = kind_string repo in
    pair string string (forge, path)
  ;;

  let to_string repo =
    let base_uri =
      let base = base_uri repo in
      match repo with
      | Sourcehut _ -> "git." ^ base
      | Tangled _ -> base
      | _ -> base ^ ".git"
    in
    "git+https://" ^ base_uri
  ;;
end

type t =
  | Host of Host.t
  | Url of string

let to_dyn =
  let open Dyn in
  function
  | Host h -> variant "Host" [ Host.to_dyn h ]
  | Url url -> variant "Url" [ string url ]
;;

let to_string = function
  | Host h -> Host.to_string h
  | Url u -> u
;;

let encode =
  let open Encoder in
  function
  | Url url -> pair string string ("uri", url)
  | Host host -> Host.encode host
;;

let decode =
  let open Decoder in
  sum
    (( "uri"
     , let+ s = string in
       Url s )
     :: List.map Host.enum ~f:(fun (name, dec) -> name, dec >>| fun x -> Host x))
;;
