open Import
module Payload = Template.Pform.Payload

module Var = struct
  module Os = struct
    type t =
      | Os
      | Os_version
      | Os_distribution
      | Os_family

    let all = [ Os; Os_version; Os_distribution; Os_family ]

    let to_string = function
      | Os -> "os"
      | Os_version -> "os_version"
      | Os_distribution -> "os_distribution"
      | Os_family -> "os_family"
    ;;

    let repr =
      Repr.variant
        "pform-var-os"
        (List.map all ~f:(fun os -> Repr.case0 (to_string os) ~test:(phys_equal os)))
    ;;

    let to_dyn = Repr.to_dyn repr
  end

  module Pkg = struct
    module Section = struct
      type t =
        | Lib
        | Libexec
        | Bin
        | Sbin
        | Toplevel
        | Share
        | Etc
        | Doc
        | Stublibs
        | Man

      let all =
        [ Lib, "lib"
        ; Libexec, "libexec"
        ; Bin, "bin"
        ; Sbin, "sbin"
        ; Toplevel, "toplevel"
        ; Share, "share"
        ; Etc, "etc"
        ; Doc, "doc"
        ; Stublibs, "stublibs"
        ; Man, "man"
        ]
      ;;

      let to_string t = List.assoc all t |> Option.value_exn

      let rec of_string x = function
        | [] -> None
        | (s, x') :: xs -> if x' = x then Some s else of_string x xs
      ;;

      let repr =
        Repr.variant
          "pform-var-pkg-section"
          (List.map all ~f:(fun (section, name) ->
             Repr.case0 name ~test:(phys_equal section)))
      ;;

      let of_string x = of_string x all
    end

    type t =
      | Switch
      | Os of Os.t
      | Build
      | Prefix
      | User
      | Group
      | Jobs
      | Arch
      | Sys_ocaml_version
      | Section_dir of Section.t

    let repr =
      Repr.variant
        "pform-var-pkg"
        [ Repr.case0 "switch" ~test:(function
            | Switch -> true
            | _ -> false)
        ; Repr.case "os" Os.repr ~proj:(function
            | Os os -> Some os
            | _ -> None)
        ; Repr.case0 "build" ~test:(function
            | Build -> true
            | _ -> false)
        ; Repr.case0 "prefix" ~test:(function
            | Prefix -> true
            | _ -> false)
        ; Repr.case0 "user" ~test:(function
            | User -> true
            | _ -> false)
        ; Repr.case0 "group" ~test:(function
            | Group -> true
            | _ -> false)
        ; Repr.case0 "jobs" ~test:(function
            | Jobs -> true
            | _ -> false)
        ; Repr.case0 "arch" ~test:(function
            | Arch -> true
            | _ -> false)
        ; Repr.case0 "sys_ocaml_version" ~test:(function
            | Sys_ocaml_version -> true
            | _ -> false)
        ; Repr.case "section_dir" Section.repr ~proj:(function
            | Section_dir s -> Some s
            | _ -> None)
        ]
    ;;

    include Repr.Poly (struct
        type nonrec t = t

        let repr = repr
      end)

    let encode_to_latest_dune_lang_version = function
      | Os s -> Os.to_string s
      | Switch -> "switch"
      | Build -> "build"
      | Prefix -> "prefix"
      | User -> "user"
      | Group -> "group"
      | Jobs -> "jobs"
      | Arch -> "arch"
      | Sys_ocaml_version -> "sys_ocaml_version"
      | Section_dir section -> Section.to_string section
    ;;

    let to_dyn t = Dyn.variant (encode_to_latest_dune_lang_version t) []
  end

  type t =
    | User_var of string
    | Nothing
    | Project_root
    | Workspace_root
    | First_dep
    | Deps
    | Targets
    | Target
    | Cc
    | Cxx
    | Ccomp_type
    | Cpp
    | Pa_cpp
    | Make
    | Ocaml_version
    | Ocaml
    | Ocamlc
    | Ocamlopt
    | Ocaml_bin_dir
    | Ocaml_stdlib_dir
    | Dev_null
    | Ext_obj
    | Ext_asm
    | Ext_lib
    | Ext_dll
    | Ext_exe
    | Ext_plugin
    | Profile
    | Context_name
    | Os_type
    | Os of Os.t
    | Architecture
    | Arch_sixtyfour
    | System
    | Model
    | Ignoring_promoted_rules
    | Input_file
    | Library_name
    | Partition
    | Impl_files
    | Intf_files
    | Test
    | Corrected_suffix
    | Inline_tests
    | Toolchain
    | Pkg of Pkg.t
    | Oxcaml_supported
    | Dune_warnings
    | Git_sha
    | Stub_dll_suffix

  let repr =
    let case0 name ctor = Repr.case0 name ~test:(phys_equal ctor) in
    Repr.variant
      "pform-var"
      [ Repr.case "User_var" Repr.string ~proj:(function
          | User_var v -> Some v
          | _ -> None)
      ; case0 "Nothing" Nothing
      ; case0 "Project_root" Project_root
      ; case0 "Workspace_root" Workspace_root
      ; case0 "First_dep" First_dep
      ; case0 "Deps" Deps
      ; case0 "Targets" Targets
      ; case0 "Target" Target
      ; case0 "Cc" Cc
      ; case0 "Cxx" Cxx
      ; case0 "Ccomp_type" Ccomp_type
      ; case0 "Cpp" Cpp
      ; case0 "Pa_cpp" Pa_cpp
      ; case0 "Make" Make
      ; case0 "Ocaml_version" Ocaml_version
      ; case0 "Ocaml" Ocaml
      ; case0 "Ocamlc" Ocamlc
      ; case0 "Ocamlopt" Ocamlopt
      ; case0 "Ocaml_bin_dir" Ocaml_bin_dir
      ; case0 "Ocaml_stdlib_dir" Ocaml_stdlib_dir
      ; case0 "Dev_null" Dev_null
      ; case0 "Ext_obj" Ext_obj
      ; case0 "Ext_asm" Ext_asm
      ; case0 "Ext_lib" Ext_lib
      ; case0 "Ext_dll" Ext_dll
      ; case0 "Ext_exe" Ext_exe
      ; case0 "Ext_plugin" Ext_plugin
      ; case0 "Profile" Profile
      ; case0 "Context_name" Context_name
      ; case0 "Os_type" Os_type
      ; Repr.case "Os" Os.repr ~proj:(function
          | Os os -> Some os
          | _ -> None)
      ; case0 "Architecture" Architecture
      ; case0 "Arch_sixtyfour" Arch_sixtyfour
      ; case0 "System" System
      ; case0 "Model" Model
      ; case0 "Ignoring_promoted_rules" Ignoring_promoted_rules
      ; case0 "Input_file" Input_file
      ; case0 "Library_name" Library_name
      ; case0 "Partition" Partition
      ; case0 "Impl_files" Impl_files
      ; case0 "Intf_files" Intf_files
      ; case0 "Test" Test
      ; case0 "Corrected_suffix" Corrected_suffix
      ; case0 "Inline_tests" Inline_tests
      ; case0 "Toolchain" Toolchain
      ; Repr.case "Pkg" Pkg.repr ~proj:(function
          | Pkg pkg -> Some pkg
          | _ -> None)
      ; case0 "Oxcaml_supported" Oxcaml_supported
      ; case0 "Dune_warnings" Dune_warnings
      ; case0 "Git_sha" Git_sha
      ; case0 "Stub_dll_suffix" Stub_dll_suffix
      ]
  ;;

  include Repr.Poly (struct
      type nonrec t = t

      let repr = repr
    end)

  let to_dyn =
    let open Dyn in
    function
    | User_var v -> variant "User_var" [ string v ]
    | Nothing -> variant "Nothing" []
    | Project_root -> variant "Project_root" []
    | Workspace_root -> variant "Workspace_root" []
    | First_dep -> variant "First_dep" []
    | Deps -> variant "Deps" []
    | Targets -> variant "Targets" []
    | Target -> variant "Target" []
    | Cc -> variant "Cc" []
    | Cxx -> variant "Cxx" []
    | Ccomp_type -> variant "Ccomp_type" []
    | Cpp -> variant "Cpp" []
    | Pa_cpp -> variant "Pa_cpp" []
    | Make -> variant "Make" []
    | Ocaml_version -> variant "Ocaml_version" []
    | Ocaml -> variant "Ocaml" []
    | Ocamlc -> variant "Ocamlc" []
    | Ocamlopt -> variant "Ocamlopt" []
    | Ocaml_bin_dir -> variant "Ocaml_bin_dir" []
    | Ocaml_stdlib_dir -> variant "Ocaml_stdlib_dir" []
    | Dev_null -> variant "Dev_null" []
    | Ext_obj -> variant "Ext_obj" []
    | Ext_asm -> variant "Ext_asm" []
    | Ext_lib -> variant "Ext_lib" []
    | Ext_dll -> variant "Ext_dll" []
    | Ext_exe -> variant "Ext_exe" []
    | Ext_plugin -> variant "Ext_plugin" []
    | Profile -> variant "Profile" []
    | Context_name -> variant "Context_name" []
    | Os_type -> variant "Os_type" []
    | Architecture -> variant "Architecture" []
    | Arch_sixtyfour -> variant "Arch_sixtyfour" []
    | System -> variant "System" []
    | Model -> variant "Model" []
    | Ignoring_promoted_rules -> variant "Ignoring_promoted_rules" []
    | Input_file -> variant "Input_file" []
    | Library_name -> variant "Library_name" []
    | Partition -> variant "Partition" []
    | Impl_files -> variant "Impl_files" []
    | Intf_files -> variant "Intf_files" []
    | Test -> variant "Test" []
    | Corrected_suffix -> variant "Corrected_suffix" []
    | Inline_tests -> variant "Inline_tests" []
    | Toolchain -> variant "Toolchain" []
    | Os os -> Os.to_dyn os
    | Pkg pkg -> Pkg.to_dyn pkg
    | Oxcaml_supported -> variant "Oxcaml_supported" []
    | Dune_warnings -> variant "Dune_warnings" []
    | Git_sha -> variant "Git_sha" []
    | Stub_dll_suffix -> variant "Stub_dll_suffix" []
  ;;

  let of_opam_global_variable_name name =
    match Pkg.Section.of_string name with
    | Some section_dir -> Some (Pkg (Pkg.Section_dir section_dir))
    | None ->
      (match name with
       | "make" -> Some Make
       | "switch" -> Some (Pkg Switch)
       | "os" -> Some (Pkg (Os Os))
       | "os-version" -> Some (Pkg (Os Os_version))
       | "os-distribution" -> Some (Pkg (Os Os_distribution))
       | "os-family" -> Some (Pkg (Os Os_family))
       | "build" -> Some (Pkg Build)
       | "prefix" -> Some (Pkg Prefix)
       | "user" -> Some (Pkg User)
       | "group" -> Some (Pkg Group)
       | "jobs" -> Some (Pkg Jobs)
       | "arch" -> Some (Pkg Arch)
       | "sys-ocaml-version" -> Some (Pkg Sys_ocaml_version)
       | _ -> None)
  ;;
end

module Artifact = struct
  open Ocaml

  type melange =
    | Cm_kind of Melange.Cm_kind.t
    | Cmt
    | Cmti

  type mod_ =
    | Cm_kind of Ocaml.Cm_kind.t
    | Melange of melange
    | Cmt
    | Cmti

  let melange_repr =
    Repr.variant
      "melange"
      [ Repr.case "Cm_kind" Melange.Cm_kind.repr ~proj:(function
          | (Cm_kind x : melange) -> Some x
          | Cmt | Cmti -> None)
      ; Repr.case0 "Cmt" ~test:(function
          | (Cmt : melange) -> true
          | Cm_kind _ | Cmti -> false)
      ; Repr.case0 "Cmti" ~test:(function
          | (Cmti : melange) -> true
          | Cm_kind _ | Cmt -> false)
      ]
  ;;

  let mod_repr =
    Repr.variant
      "mod"
      [ Repr.case "Cm_kind" Ocaml.Cm_kind.repr ~proj:(function
          | (Cm_kind x : mod_) -> Some x
          | Melange _ | Cmt | Cmti -> None)
      ; Repr.case "Melange" melange_repr ~proj:(function
          | (Melange x : mod_) -> Some x
          | Cm_kind _ | Cmt | Cmti -> None)
      ; Repr.case0 "Cmt" ~test:(function
          | (Cmt : mod_) -> true
          | Cm_kind _ | Melange _ | Cmti -> false)
      ; Repr.case0 "Cmti" ~test:(function
          | (Cmti : mod_) -> true
          | Cm_kind _ | Melange _ | Cmt -> false)
      ]
  ;;

  type t =
    | Mod of mod_
    | Lib of Mode.t

  let repr =
    Repr.variant
      "artifact"
      [ Repr.case "Mod" mod_repr ~proj:(function
          | Mod x -> Some x
          | Lib _ -> None)
      ; Repr.case "Lib" Mode.repr ~proj:(function
          | Lib x -> Some x
          | Mod _ -> None)
      ]
  ;;

  include Repr.Poly (struct
      type nonrec t = t

      let repr = repr
    end)

  let ext = function
    | Mod (Cmt | Melange Cmt) -> Filename.Extension.cmt
    | Mod (Cmti | Melange Cmti) -> Filename.Extension.cmti
    | Mod (Cm_kind cm_kind) -> Cm_kind.ext cm_kind
    | Mod (Melange (Cm_kind cm_kind)) -> Melange.Cm_kind.ext cm_kind
    | Lib mode -> Mode.compiled_lib_ext mode
  ;;

  let name = function
    | Mod (Melange (Cm_kind Cmj)) -> "cmj"
    | Mod (Melange _) as artifact ->
      "melange." ^ (ext artifact |> Filename.Extension.drop_dot)
    | artifact -> ext artifact |> Filename.Extension.drop_dot
  ;;

  let all =
    Mod Cmt
    :: Mod Cmti
    :: Mod (Melange (Cm_kind Cmi))
    :: Mod (Melange (Cm_kind Cmj))
    :: Mod (Melange Cmt)
    :: Mod (Melange Cmti)
    :: (List.map ~f:(fun kind -> Mod (Cm_kind kind)) Cm_kind.all
        @ List.map ~f:(fun mode -> Lib mode) Mode.all)
  ;;

  let to_dyn = Repr.to_dyn repr
end

module Macro = struct
  type t =
    | Exe
    | Dep
    | Bin
    | Lib of
        { lib_exec : bool
        ; lib_private : bool
        }
    | Lib_available
    | Bin_available
    | File_available
    | Version
    | Read
    | Read_strings
    | Read_lines
    | Path_no_dep
    | Ocaml_config
    | Rocq_config
    | Env
    | Melange_emit
    | Artifact of Artifact.t
    | Pkg
    | Pkg_self
    | Ppx

  let repr =
    let lib_repr =
      Repr.record
        "lib"
        [ Repr.field "lib_exec" Repr.bool ~get:fst
        ; Repr.field "lib_private" Repr.bool ~get:snd
        ]
    in
    Repr.variant
      "macro"
      [ Repr.case0 "Exe" ~test:(function
          | Exe -> true
          | _ -> false)
      ; Repr.case0 "Dep" ~test:(function
          | Dep -> true
          | _ -> false)
      ; Repr.case0 "Bin" ~test:(function
          | Bin -> true
          | _ -> false)
      ; Repr.case "Lib" lib_repr ~proj:(function
          | Lib { lib_exec; lib_private } -> Some (lib_exec, lib_private)
          | _ -> None)
      ; Repr.case0 "Lib_available" ~test:(function
          | Lib_available -> true
          | _ -> false)
      ; Repr.case0 "Bin_available" ~test:(function
          | Bin_available -> true
          | _ -> false)
      ; Repr.case0 "File_available" ~test:(function
          | File_available -> true
          | _ -> false)
      ; Repr.case0 "Version" ~test:(function
          | Version -> true
          | _ -> false)
      ; Repr.case0 "Read" ~test:(function
          | Read -> true
          | _ -> false)
      ; Repr.case0 "Read_strings" ~test:(function
          | Read_strings -> true
          | _ -> false)
      ; Repr.case0 "Read_lines" ~test:(function
          | Read_lines -> true
          | _ -> false)
      ; Repr.case0 "Path_no_dep" ~test:(function
          | Path_no_dep -> true
          | _ -> false)
      ; Repr.case0 "Ocaml_config" ~test:(function
          | Ocaml_config -> true
          | _ -> false)
      ; Repr.case0 "Rocq_config" ~test:(function
          | Rocq_config -> true
          | _ -> false)
      ; Repr.case0 "Env" ~test:(function
          | Env -> true
          | _ -> false)
      ; Repr.case0 "Melange_emit" ~test:(function
          | Melange_emit -> true
          | _ -> false)
      ; Repr.case "Artifact" Artifact.repr ~proj:(function
          | Artifact x -> Some x
          | _ -> None)
      ; Repr.case0 "Pkg" ~test:(function
          | Pkg -> true
          | _ -> false)
      ; Repr.case0 "Pkg_self" ~test:(function
          | Pkg_self -> true
          | _ -> false)
      ; Repr.case0 "Ppx" ~test:(function
          | Ppx -> true
          | _ -> false)
      ]
  ;;

  include Repr.Poly (struct
      type nonrec t = t

      let repr = repr
    end)

  let to_dyn = Repr.to_dyn repr

  let encode = function
    | Exe -> Ok "exe"
    | Dep -> Ok "dep"
    | Bin -> Ok "bin"
    | Lib { lib_exec = false; lib_private = false } -> Ok "lib"
    | Lib { lib_exec = true; lib_private = false } -> Ok "libexec"
    | Lib { lib_exec = false; lib_private = true } -> Ok "lib-private"
    | Lib { lib_exec = true; lib_private = true } -> Ok "libexec-private"
    | Lib_available -> Ok "lib-available"
    | Bin_available -> Ok "bin-available"
    | File_available -> Ok "file-available"
    | Version -> Ok "version"
    | Read -> Ok "read"
    | Read_strings -> Ok "read-strings"
    | Read_lines -> Ok "read-lines"
    | Path_no_dep -> Error `Pform_was_deleted
    | Ocaml_config -> Ok "ocaml-config"
    | Rocq_config -> Ok "rocq"
    | Env -> Ok "env"
    | Melange_emit -> Ok "melange.emit"
    | Pkg -> Ok "pkg"
    | Pkg_self -> Ok "pkg-self"
    | Ppx -> Ok "ppx"
    | Artifact a -> Ok (Artifact.name a)
  ;;
end

module Macro_invocation = struct
  type t =
    { macro : Macro.t
    ; payload : Payload.t
    }

  let to_dyn { macro; payload } =
    Dyn.record [ "macro", Macro.to_dyn macro; "payload", Payload.to_dyn payload ]
  ;;

  let compare { macro; payload } t =
    let open Ordering.O in
    let= () = Macro.compare macro t.macro in
    Payload.compare payload t.payload
  ;;

  module Args = struct
    let whole { payload; _ } = Payload.Args.whole payload

    let lsplit2 { payload; macro } loc =
      Payload.Args.lsplit2 payload loc
      |> Result.map_error ~f:(fun (user_message : User_message.t) ->
        let paragraphs =
          match Macro.encode macro with
          | Ok name ->
            let header = Pp.textf "Incorrect arguments for macro %s." name in
            header :: user_message.paragraphs
          | Error `Pform_was_deleted -> user_message.paragraphs
        in
        { user_message with paragraphs })
    ;;

    let lsplit2_exn t loc = lsplit2 t loc |> User_error.ok_exn
    let split { payload; _ } = Payload.Args.split payload
  end
end

module T = struct
  type t =
    | Var of Var.t
    | Macro of Macro_invocation.t

  let to_dyn e =
    let open Dyn in
    match e with
    | Var v -> variant "Var" [ Var.to_dyn v ]
    | Macro macro_invocation ->
      variant "Macro" [ Macro_invocation.to_dyn macro_invocation ]
  ;;

  let compare x y =
    match x, y with
    | Var x, Var y -> Var.compare x y
    | Var _, _ -> Lt
    | _, Var _ -> Gt
    | Macro a, Macro b -> Macro_invocation.compare a b
  ;;
end

include T
module Map = Map.Make (T)

type encode_result =
  | Success of
      { name : string
      ; payload : Payload.t option
      }
  | Pform_was_deleted

let encode_to_latest_dune_lang_version t =
  match t with
  | Var x ->
    (match
       match x with
       | User_var x -> Some x
       | Nothing -> None
       | Project_root -> Some "project_root"
       | Workspace_root -> Some "workspace_root"
       | First_dep -> None
       | Deps -> Some "deps"
       | Targets -> Some "targets"
       | Target -> Some "target"
       | Cc -> Some "cc"
       | Cxx -> Some "cxx"
       | Ccomp_type -> Some "ccomp_type"
       | Cpp -> Some "cpp"
       | Pa_cpp -> Some "pa_cpp"
       | Make -> Some "make"
       | Ocaml_version -> Some "ocaml_version"
       | Ocaml -> Some "ocaml"
       | Ocamlc -> Some "ocamlc"
       | Ocamlopt -> Some "ocamlopt"
       | Ocaml_bin_dir -> Some "ocaml_bin"
       | Ocaml_stdlib_dir -> Some "ocaml_where"
       | Dev_null -> Some "null"
       | Ext_obj -> Some "ext_obj"
       | Ext_asm -> Some "ext_asm"
       | Ext_lib -> Some "ext_lib"
       | Ext_dll -> Some "ext_dll"
       | Ext_exe -> Some "ext_exe"
       | Ext_plugin -> Some "ext_plugin"
       | Profile -> Some "profile"
       | Context_name -> Some "context_name"
       | Os_type -> Some "os_type"
       | Architecture -> Some "architecture"
       | Arch_sixtyfour -> Some "arch_sixtyfour"
       | System -> Some "system"
       | Model -> Some "model"
       | Ignoring_promoted_rules -> Some "ignoring_promoted_rules"
       | Input_file -> Some "input_file"
       | Library_name -> Some "library-name"
       | Partition -> Some "partition"
       | Impl_files -> Some "impl-files"
       | Intf_files -> Some "intf-files"
       | Test -> Some "test"
       | Corrected_suffix -> Some "corrected-suffix"
       | Inline_tests -> Some "inline_tests"
       | Toolchain -> Some "toolchain"
       | Os os -> Some (Var.Os.to_string os)
       | Pkg pkg -> Some (Var.Pkg.encode_to_latest_dune_lang_version pkg)
       | Oxcaml_supported -> Some "oxcaml_supported"
       | Dune_warnings -> Some "dune-warnings"
       | Git_sha -> Some "git-sha"
       | Stub_dll_suffix -> Some "stub_dll_suffix"
     with
     | None -> Pform_was_deleted
     | Some name -> Success { name; payload = None })
  | Macro { macro; payload } ->
    (match Macro.encode macro with
     | Error `Pform_was_deleted -> Pform_was_deleted
     | Ok name -> Success { name; payload = Some payload })
;;

let describe_kind = function
  | Var _ -> "variable"
  | Macro _ -> "macro"
;;

module With_versioning_info = struct
  type 'a t =
    | No_info of 'a
    | Since of 'a * Syntax.t * Syntax.Version.t
    | Deleted_in of 'a * Syntax.Version.t * User_message.Style.t Pp.t list
    | Renamed_in of 'a * Syntax.Version.t * string

  let get_data = function
    | No_info x | Since (x, _, _) | Deleted_in (x, _, _) | Renamed_in (x, _, _) -> x
  ;;

  let renamed_in x ~new_name ~version = Renamed_in (x, version, new_name)
  let deleted_in ~version ?(repl = []) kind = Deleted_in (kind, version, repl)
  let since ?(what = Stanza.syntax) ~version v = Since (v, what, version)

  let to_dyn f =
    let open Dyn in
    function
    | No_info x -> variant "No_info" [ f x ]
    | Since (x, _, v) -> variant "Since" [ f x; Syntax.Version.to_dyn v ]
    | Deleted_in (x, v, repl) ->
      variant
        "Deleted_in"
        [ f x
        ; Syntax.Version.to_dyn v
        ; List
            (List.map repl ~f:(fun pp ->
               Dyn.String (Stdlib.Format.asprintf "%a" Pp.to_fmt pp)))
        ]
    | Renamed_in (x, v, s) ->
      variant "Renamed_in" [ f x; Syntax.Version.to_dyn v; string s ]
  ;;
end

open With_versioning_info

module Env = struct
  type 'a map = 'a With_versioning_info.t String.Map.t

  type t =
    { extensions : Syntax.Version.t Syntax.Map.t
    ; syntax_version : Syntax.Version.t
    ; vars : Var.t map
    ; macros : Macro.t map
    }

  let syntax_version t = t.syntax_version

  let pkg =
    let macros =
      let macro (x : Macro.t) = No_info x in
      String.Map.of_list_exn [ "pkg", macro Pkg; "pkg-self", macro Pkg_self ]
    in
    let vars =
      let pkg =
        [ "switch", Var.Pkg.Switch
        ; "os", Os Os
        ; "os_version", Os Os_version
        ; "os_distribution", Os Os_distribution
        ; "os_family", Os Os_family
        ; "build", Build
        ; "prefix", Prefix
        ; "user", User
        ; "group", Group
        ; "arch", Arch
        ; "jobs", Jobs
        ; "sys_ocaml_version", Sys_ocaml_version
        ]
        |> List.rev_append
             (List.rev_map Var.Pkg.Section.all ~f:(fun (section, name) ->
                name, Var.Pkg.Section_dir section))
        |> List.rev_map ~f:(fun (x, y) -> x, No_info (Var.Pkg y))
      in
      let vars =
        ("make", No_info Var.Make) :: ("context_name", No_info Var.Context_name) :: pkg
      in
      String.Map.of_list_exn vars
    in
    fun syntax_lang syntax_version ->
      { vars
      ; macros
      ; syntax_version
      ; extensions = Syntax.Map.singleton syntax_lang syntax_version
      }
  ;;

  let initial =
    let macros =
      let macro (x : Macro.t) = No_info x in
      let artifact x =
        let name = Artifact.name x in
        let version =
          match x with
          | Mod Cmt | Mod Cmti -> 3, 21
          | Mod (Melange _) -> 3, 26
          | _ -> 2, 0
        in
        name, since ~version (Macro.Artifact x)
      in
      String.Map.of_list_exn
        ([ "exe", macro Exe
         ; "bin", macro Bin
         ; "lib", macro (Lib { lib_exec = false; lib_private = false })
         ; "libexec", macro (Lib { lib_exec = true; lib_private = false })
         ; ( "lib-private"
           , since ~version:(2, 1) (Macro.Lib { lib_exec = false; lib_private = true }) )
         ; ( "libexec-private"
           , since ~version:(2, 1) (Macro.Lib { lib_exec = true; lib_private = true }) )
         ; "lib-available", macro Lib_available
         ; "bin-available", since ~version:(3, 0) Macro.Bin_available
         ; "file-available", macro File_available
         ; "version", macro Version
         ; "read", macro Read
         ; "read-lines", macro Read_lines
         ; "read-strings", macro Read_strings
         ; "dep", since ~version:(1, 0) Macro.Dep
         ; "path", renamed_in ~version:(1, 0) ~new_name:"dep" Macro.Dep
         ; ( "findlib"
           , renamed_in
               ~version:(1, 0)
               ~new_name:"lib"
               (Macro.Lib { lib_exec = false; lib_private = false }) )
         ; "path-no-dep", deleted_in ~version:(1, 0) Macro.Path_no_dep
         ; "ocaml-config", macro Ocaml_config
         ; "env", since ~version:(1, 4) Macro.Env
         ; "melange.emit", since ~version:(3, 25) Macro.Melange_emit
         ; ( "melange.cmj"
           , since ~version:(3, 26) (Macro.Artifact (Mod (Melange (Cm_kind Cmj)))) )
         ; "ppx", since ~version:(3, 21) Macro.Ppx
         ; "pkg", since ~version:(3, 24) Macro.Pkg
         ; "rocq", macro Rocq_config
         ]
         @ List.map ~f:artifact Artifact.all)
    in
    let vars =
      let lowercased =
        [ "cpp", Var.Cpp
        ; "pa_cpp", Pa_cpp
        ; "ocaml", Ocaml
        ; "ocamlc", Ocamlc
        ; "ocamlopt", Ocamlopt
        ; "arch_sixtyfour", Arch_sixtyfour
        ; "make", Make
        ; "cc", Cc
        ; "cxx", Cxx
        ]
      in
      let uppercased =
        List.map lowercased ~f:(fun (k, v) ->
          String.uppercase k, renamed_in v ~new_name:k ~version:(1, 0))
      in
      let lowercased = List.map lowercased ~f:(fun (k, v) -> k, No_info v) in
      let other : (string * Var.t With_versioning_info.t) list =
        [ "targets", since ~version:(1, 0) Var.Targets
        ; "target", since ~version:(1, 11) Var.Target
        ; "deps", since ~version:(1, 0) Var.Deps
        ; "project_root", since ~version:(1, 0) Var.Project_root
        ; ( "<"
          , deleted_in
              Var.First_dep
              ~version:(1, 0)
              ~repl:
                [ Pp.text
                    "Use a named dependency instead:\n\n\
                    \  (deps (:x <dep>) ...)\n\
                    \   ... %{x} ..."
                ] )
        ; "@", renamed_in ~version:(1, 0) ~new_name:"targets" Var.Deps
        ; "^", renamed_in ~version:(1, 0) ~new_name:"deps" Var.Targets
        ; ( "SCOPE_ROOT"
          , renamed_in ~version:(1, 0) ~new_name:"project_root" Var.Project_root )
        ; "-verbose", deleted_in ~version:(3, 0) Var.Nothing
        ; "ocaml_bin", No_info Ocaml_bin_dir
        ; "ocaml_version", No_info Ocaml_version
        ; "ocaml_where", No_info Ocaml_stdlib_dir
        ; "ccomp_type", since ~version:(3, 0) Var.Ccomp_type
        ; "null", No_info Dev_null
        ; "ext_obj", No_info Ext_obj
        ; "ext_asm", No_info Ext_asm
        ; "ext_lib", No_info Ext_lib
        ; "ext_dll", No_info Ext_dll
        ; "ext_exe", No_info Ext_exe
        ; "ext_plugin", since ~version:(2, 4) Var.Ext_plugin
        ; "profile", No_info Profile
        ; "workspace_root", No_info Workspace_root
        ; "context_name", No_info Context_name
        ; "ROOT", renamed_in ~version:(1, 0) ~new_name:"workspace_root" Var.Workspace_root
        ; "os_type", since ~version:(1, 10) Var.Os_type
        ; "architecture", since ~version:(1, 10) Var.Architecture
        ; "system", since ~version:(1, 10) Var.System
        ; "model", since ~version:(1, 10) Var.Model
        ; "ignoring_promoted_rules", since ~version:(1, 10) Var.Ignoring_promoted_rules
        ; "library-name", No_info Library_name
        ; "partition", since ~version:(3, 8) Var.Partition
        ; "impl-files", No_info Impl_files
        ; "intf-files", No_info Intf_files
        ; "test", No_info Test
        ; "input-file", since ~version:(1, 0) Var.Input_file
        ; "corrected-suffix", No_info Corrected_suffix
        ; "inline_tests", No_info Inline_tests
        ; "toolchains", since ~version:(3, 0) Var.Toolchain
        ; ( "oxcaml_supported"
          , since ~what:Oxcaml.syntax ~version:(0, 1) Var.Oxcaml_supported )
        ; "dune-warnings", since ~version:(3, 21) Var.Dune_warnings
        ; "git-sha", since ~version:(3, 24) Var.Git_sha
        ; "stub_dll_suffix", since ~version:(3, 27) Var.Stub_dll_suffix
        ]
      in
      let os =
        List.map Var.Os.all ~f:(fun v ->
          Var.Os.to_string v, since ~version:(3, 20) (Var.Os v))
      in
      String.Map.of_list_exn (List.concat [ lowercased; uppercased; other; os ])
    in
    fun ~stanza:syntax_version ~extensions ->
      let extensions =
        Syntax.Map.of_list_exn ((Stanza.syntax, syntax_version) :: extensions)
      in
      { syntax_version; vars; macros; extensions }
  ;;

  let package_enabled_if =
    let vars =
      let os = List.map Var.Os.all ~f:(fun v -> Var.Os.to_string v, No_info (Var.Os v)) in
      (* CR-someday rgrinberg: This has to be disabled for multi context builds *)
      ("architecture", No_info Var.Architecture) :: os |> String.Map.of_list_exn
    in
    fun ~stanza:syntax_version ->
      { syntax_version
      ; vars
      ; macros = String.Map.empty
      ; extensions = Syntax.Map.singleton Stanza.syntax syntax_version
      }
  ;;

  let lt_renamed_input_file t =
    { t with
      vars =
        String.Map.set
          t.vars
          "<"
          (renamed_in ~new_name:"input-file" ~version:(1, 0) Var.Input_file)
    }
  ;;

  let find_extension ~loc ~name defined extension =
    match Syntax.Map.find defined extension with
    | Some version -> version
    | None ->
      let extension = Syntax.name extension |> Syntax.Name.to_string in
      User_error.raise
        ~loc
        [ Pp.textf "Can't parse the variable %s without the %s extension" name extension ]
        ~hints:
          [ Pp.textf "Try enabling the extension with (using %s <version>)" extension ]
  ;;

  let find_pform map (pform : Template.Pform.t) =
    match String.Map.find map pform.name with
    | Some v -> v
    | None ->
      User_error.raise
        ~loc:pform.loc
        [ Pp.textf
            "Unknown %s %s"
            (Template.Pform.describe_kind pform)
            (Template.Pform.describe pform)
        ]
  ;;

  let parse map versions ({ loc; name; _ } as pform : Template.Pform.t) =
    match find_pform map pform with
    | No_info v -> v
    | Since (v, what, min_version) ->
      let version = find_extension ~loc ~name versions what in
      if version >= min_version
      then v
      else Syntax.Error.since loc what min_version ~what:(Template.Pform.describe pform)
    | Renamed_in (v, in_version, new_name) ->
      let version = find_extension ~loc ~name versions Stanza.syntax in
      if version < in_version
      then v
      else
        Syntax.Error.renamed_in
          loc
          Stanza.syntax
          in_version
          ~what:(Template.Pform.describe pform)
          ~to_:(Template.Pform.describe { pform with name = new_name })
    | Deleted_in (v, in_version, repl) ->
      let version = find_extension ~loc ~name versions Stanza.syntax in
      if version < in_version
      then v
      else (
        let what = Template.Pform.describe pform in
        Syntax.Error.deleted_in loc Stanza.syntax in_version ~what ~repl)
  ;;

  let parse t (pform : Template.Pform.t) =
    match pform.payload with
    | None -> Var (parse t.vars t.extensions pform)
    | Some payload -> Macro { macro = parse t.macros t.extensions pform; payload }
  ;;

  let unsafe_parse_without_checking_version map pform =
    With_versioning_info.get_data (find_pform map pform)
  ;;

  let unsafe_parse_without_checking_version t (pform : Template.Pform.t) =
    match pform.payload with
    | None -> Var (unsafe_parse_without_checking_version t.vars pform)
    | Some payload ->
      Macro { macro = unsafe_parse_without_checking_version t.macros pform; payload }
  ;;

  let to_dyn { syntax_version = _; extensions; vars; macros } =
    let open Dyn in
    record
      [ "extensions", Syntax.Map.to_dyn Syntax.Version.to_dyn extensions
      ; "vars", String.Map.to_dyn (to_dyn Var.to_dyn) vars
      ; "macros", String.Map.to_dyn (to_dyn Macro.to_dyn) macros
      ]
  ;;

  let add_user_vars t vars =
    { t with
      vars =
        List.fold_left vars ~init:t.vars ~f:(fun vars var ->
          String.Map.set vars var (No_info (Var.User_var var)))
    }
  ;;
end
