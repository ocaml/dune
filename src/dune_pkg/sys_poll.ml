open Import
open Fiber.O

type t =
  { arch : string option Fiber.t
  ; os : string option Fiber.t
  ; os_version : string option Fiber.t
  ; os_distribution : string option Fiber.t
  ; os_family : string option Fiber.t
  ; sys_ocaml_version : string option Fiber.t
  }

let apply_or_skip_empty f = function
  | None | Some "" -> None
  | Some s -> Some (f s)
;;

let norm = function
  | "" -> None
  | s -> Some (String.lowercase s)
;;

let normalise_arch raw =
  match String.lowercase_ascii raw with
  | "x86" | "i386" | "i486" | "i586" | "i686" -> "x86_32"
  | "x86_64" | "amd64" -> "x86_64"
  | "powerpc" | "ppc" | "ppcle" -> "ppc32"
  | "ppc64" | "ppc64le" -> "ppc64"
  | "aarch64_be" | "aarch64" -> "arm64"
  | a
    when a = "armv8b"
         || a = "armv8l"
         || List.exists
              ~f:(fun prefix -> String.starts_with ~prefix a)
              [ "armv5"; "armv6"; "earmv6"; "armv7"; "earmv7" ] -> "arm32"
  | s -> s
;;

let normalise_os raw =
  match String.lowercase raw with
  | "darwin" | "osx" -> "macos"
  | s -> s
;;

let run_capture_line ~path ~prog ~args =
  match Bin.which ~path prog with
  | None -> Fiber.return None
  | Some prog -> Process.run_capture_line ~display:Quiet Strict prog args >>| norm
;;

module Config_override_variables = struct
  let string_option_config name =
    let config = Config.make ~name ~of_string:(fun s -> Ok (Some s)) ~default:None in
    fun () -> Config.get config
  ;;

  let os = string_option_config "os"
  let arch = string_option_config "arch"
  let os_distribution = string_option_config "os_distribution"
  let os_family = string_option_config "os_family"
  let os_version = string_option_config "os_version"
  let sys_ocaml_version = string_option_config "sys_ocaml_version"
end

(* CR-rgrinberg: do we need to call [uname] for every single option? Can't we
   call [uname -a] and extract everything from there *)
let uname ~path args = run_capture_line ~path ~prog:"uname" ~args
let lsb_release ~path args = run_capture_line ~path ~prog:"lsb_release" ~args

external get_windows_version : unit -> int * int * int * int = "OPAMW_GetWindowsVersion"
external get_architecture : unit -> int = "OPAMW_GetArchitecture"

let arch ~path =
  match Config_override_variables.arch () with
  | Some arch -> Fiber.return (Some arch)
  | None ->
    (match Sys.os_type with
     | "Unix" | "Cygwin" -> uname ~path [ "-m" ]
     | "Win32" ->
       Fiber.return
       @@
         (match get_architecture () with
         | 0 -> Some "x86_64"
         | 1 -> Some "arm32"
         | 2 -> Some "arm64"
         | 3 -> Some "ia64"
         | 4 -> Some "x86_32"
         | _ -> None)
     | _ -> Fiber.return None)
    >>| apply_or_skip_empty normalise_arch
;;

let os ~path =
  match Config_override_variables.os () with
  | Some os -> Fiber.return (Some os)
  | None ->
    (match Sys.os_type with
     | "Unix" -> uname ~path [ "-s" ]
     | s -> Fiber.return (norm s))
    >>| apply_or_skip_empty normalise_os
;;

let maybe_read_lines p = Io.String_path.lines_of_file p |> Result.to_option

let parse_os_release lines =
  List.filter_map lines ~f:(fun line ->
    match Scanf.sscanf line "%s@= %s" (fun k v -> k, v) with
    | Error _ -> None
    | Ok (key, v) ->
      Some
        ( key
        , match Scanf.sscanf v "\"%s@\"" Fun.id with
          | Ok contents -> contents
          | Error _ ->
            (match Scanf.sscanf v "'%s@'" Fun.id with
             | Ok contents -> contents
             | Error _ -> v) ))
;;

let os_release_fields () =
  match
    List.find_map [ "/etc/os-release"; "/usr/lib/os-release" ] ~f:maybe_read_lines
  with
  | None -> []
  | Some release_lines -> parse_os_release release_lines
;;

let os_version ~android_release ~os ~os_release_fields ~path =
  match Config_override_variables.os_version () with
  | Some os_version -> Fiber.return (Some os_version)
  | None ->
    os
    >>= (function
     | Some "linux" ->
       android_release
       >>= (function
        | Some android -> Fiber.return @@ norm android
        | None ->
          lsb_release ~path [ "-s"; "-r" ]
          >>| (function
           | Some lsb -> norm lsb
           | None ->
             List.assoc (Lazy.force os_release_fields) "VERSION_ID" |> Option.bind ~f:norm))
     | Some "macos" ->
       run_capture_line ~path ~prog:"sw_vers" ~args:[ "-productVersion" ]
       >>| Option.bind ~f:norm
     | Some "win32" ->
       if Sys.win32
       then (
         let major, minor, build, _ = get_windows_version () in
         Some (Printf.sprintf "%d.%d.%d" major minor build) |> Fiber.return)
       else Fiber.return None
     | Some "cygwin" ->
       run_capture_line ~path ~prog:"cmd" ~args:[ "/C"; "ver" ]
       >>| Option.bind ~f:(fun s ->
         match Scanf.sscanf s "%_s@[ Version %s@]" Fun.id with
         | Ok s -> norm s
         | Error _ -> None)
     | Some "freebsd" -> uname ~path [ "-U" ] >>| Option.bind ~f:norm
     | _ -> uname ~path [ "-r" ] >>| Option.bind ~f:norm)
;;

let os_distribution ~os ~android_release ~os_release_fields ~path =
  match Config_override_variables.os_distribution () with
  | Some os_distribution -> Fiber.return (Some os_distribution)
  | None ->
    os
    >>= (function
     | Some "macos" as macos ->
       Fiber.return
       @@
       if Bin.which ~path "brew" <> None
       then Some "homebrew"
       else if Bin.which ~path "port" <> None
       then Some "macports"
       else macos
     | Some "linux" as linux ->
       android_release
       >>= (function
        | Some _ -> Fiber.return @@ Some "android"
        | None ->
          (match List.assoc (Lazy.force os_release_fields) "ID" with
           | Some os_release_field -> Fiber.return @@ norm os_release_field
           | None ->
             lsb_release ~path [ "-i"; "-s" ]
             >>| (function
              | Some lsb_release -> norm lsb_release
              | None ->
                (match
                   List.find_map
                     ~f:maybe_read_lines
                     [ "/etc/redhat-release"
                     ; "/etc/centos-release"
                     ; "/etc/gentoo-release"
                     ; "/etc/issue"
                     ]
                 with
                 | None | Some [] -> linux
                 | Some (s :: _) ->
                   (match Scanf.sscanf s " %s " Fun.id with
                    | Error _ -> linux
                    | Ok s -> norm s)))))
     | Some "win32" as os ->
       uname ~path [ "-s" ]
       >>| (function
        (* The output of `uname -s` generally looks like this:
           - Cygwin :: CYGWIN_NT-10.0-26200
           - MSYS2 (MSYS env) :: MSYS_NT-10.0-26200
           - MSYS2 (any other env) :: MINGW64_NT-10.0-26200 *)
        | Some s when String.starts_with s ~prefix:"cygwin" -> Some "cygwin"
        | Some s
          when String.starts_with s ~prefix:"msys" || String.starts_with s ~prefix:"mingw"
          -> Some "msys2"
        | _ -> os)
     | os -> Fiber.return os)
;;

let os_family ~os_distribution ~os_release_fields ~os =
  match Config_override_variables.os_family () with
  | Some os_family -> Fiber.return (Some os_family)
  | None ->
    os
    >>= (function
     | Some ("freebsd" | "openbsd" | "netbsd" | "dragonfly") -> Fiber.return @@ Some "bsd"
     | Some ("win32" | "cygwin") -> Fiber.return @@ Some "windows"
     | Some "linux" ->
       (match List.assoc (Lazy.force os_release_fields) "ID_LIKE" with
        | None -> os_distribution
        | Some "" -> os_distribution
        | Some s ->
          (* first word *)
          (match Scanf.sscanf s " %s" Fun.id with
           | Error _ -> os_distribution
           | Ok s -> Fiber.return @@ norm s))
     | _ -> os_distribution)
;;

let sys_ocaml_version ~path =
  match Config_override_variables.sys_ocaml_version () with
  | Some sys_ocaml_version -> Fiber.return (Some sys_ocaml_version)
  | None -> run_capture_line ~path ~prog:"ocamlc" ~args:[ "-vnum" ]
;;

let make_lazy ~name f =
  let lazy_ = Memo.lazy_ ~name (fun () -> Memo.of_reproducible_fiber (f ())) in
  Memo.run (Memo.Lazy.force lazy_)
;;

let make ~path =
  let arch = make_lazy ~name:"sys-poll-arch" (fun () -> arch ~path) in
  let os = make_lazy ~name:"sys-poll-os" (fun () -> os ~path) in
  let os_release_fields = lazy (os_release_fields ()) in
  let android_release =
    make_lazy ~name:"sys-poll-android-release" (fun () ->
      run_capture_line ~path ~prog:"getprop" ~args:[ "ro.build.version.release" ])
  in
  let os_version =
    make_lazy ~name:"sys-poll-os-version" (fun () ->
      os_version ~android_release ~os_release_fields ~os ~path)
  in
  let os_distribution =
    make_lazy ~name:"sys-poll-os-distribution" (fun () ->
      os_distribution ~android_release ~os_release_fields ~os ~path)
  in
  let os_family =
    make_lazy ~name:"sys-poll-os-family" (fun () ->
      os_family ~os_release_fields ~os_distribution ~os)
  in
  let sys_ocaml_version =
    make_lazy ~name:"sys-poll-sys-ocaml-version" (fun () -> sys_ocaml_version ~path)
  in
  { arch; os; os_version; os_distribution; os_family; sys_ocaml_version }
;;

let arch t = t.arch
let os t = t.os
let os_version t = t.os_version
let os_distribution t = t.os_distribution
let os_family t = t.os_family
let sys_ocaml_version t = t.sys_ocaml_version

let solver_env_from_current_system t =
  let entry k f =
    let+ v = f t in
    k, Option.map v ~f:Variable_value.string
  in
  (* TODO this will rerun `uname` multiple times with the same arguments
     unless it is memoized *)
  Fiber.all
    [ entry Package_variable_name.arch arch
    ; entry Package_variable_name.os os
    ; entry Package_variable_name.os_version os_version
    ; entry Package_variable_name.os_distribution os_distribution
    ; entry Package_variable_name.os_family os_family
    ; entry Package_variable_name.sys_ocaml_version sys_ocaml_version
    ]
  >>| List.fold_left ~init:Solver_env.Variables.empty ~f:(fun solver_env (var, data) ->
    match data with
    | Some value -> Solver_env.Variables.set solver_env var value
    | None -> solver_env)
;;

let host_platform_exn env =
  let value name =
    Option.map (Solver_env.Variables.get env name) ~f:Variable_value.to_string
  in
  let error hint =
    User_error.raise
      [ Pp.text "Could not determine the current operating system and architecture." ]
      ~hints:[ Pp.text hint ]
  in
  match value Package_variable_name.os, value Package_variable_name.arch with
  | Some "", _ -> error "Unset DUNE_CONFIG__OS or give it a non-empty value."
  | _, Some "" -> error "Unset DUNE_CONFIG__ARCH or give it a non-empty value."
  | None, _ | _, None -> error "On Unix, check that uname is available on PATH."
  | Some _, Some _ -> Solver_env.Variables.default_platform env
;;
