type t =
  { home_dir : string
  ; cache_dir : string
  ; config_dir : string
  ; data_dir : string
  ; state_dir : string
  ; runtime_dir : string option
  }

let ( / ) = Filename.concat

type known_folder =
  | InternetCache
  | LocalAppData

external get_known_folder_path
  :  known_folder
  -> string option
  = "dune_xdg__get_known_folder_path"

let create ?win32 ~env () =
  let win32 =
    match win32 with
    | None -> Sys.win32
    | Some s -> s
  in
  let home_dir =
    let var = if win32 then "USERPROFILE" else "HOME" in
    match env var with
    | None -> ""
    | Some s -> s
  in
  let make env_var unix_default win32_folder =
    let default =
      if win32
      then (
        match get_known_folder_path win32_folder with
        | None -> ""
        | Some s -> s)
      else unix_default
    in
    match env env_var with
    | None -> default
    | Some s when Filename.is_relative s -> default
    | Some s -> s
  in
  let cache_dir = make "XDG_CACHE_HOME" (home_dir / ".cache") InternetCache in
  let config_dir = make "XDG_CONFIG_HOME" (home_dir / ".config") LocalAppData in
  let data_dir = make "XDG_DATA_HOME" (home_dir / ".local" / "share") LocalAppData in
  let state_dir = make "XDG_STATE_HOME" (home_dir / ".local" / "state") LocalAppData in
  let runtime_dir =
    match env "XDG_RUNTIME_DIR" with
    | None -> None
    | Some s when Filename.is_relative s -> None
    | Some _ as s -> s
  in
  { home_dir; cache_dir; config_dir; data_dir; state_dir; runtime_dir }
;;

let home_dir t = t.home_dir
let config_dir t = t.config_dir
let data_dir t = t.data_dir
let cache_dir t = t.cache_dir
let state_dir t = t.state_dir
let runtime_dir t = t.runtime_dir
