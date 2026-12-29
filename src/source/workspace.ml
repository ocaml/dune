open Import
open Dune_lang.Decoder

include struct
  open Dune_lang
  module Dune_env = Dune_env
  module File_binding = File_binding
  module Package_variable_name = Package_variable_name
  module Lib_name = Lib_name
end

module Pin_stanza = Dune_lang.Pin_stanza
module Repository = Dune_pkg.Pkg_workspace.Repository
module Solver_env = Dune_pkg.Solver_env

let default_repositories = [ Repository.overlay; Repository.upstream ]

module Lock_dir = struct
  type t =
    { loc : Loc.t
    ; path : Path.Source.t
    ; version_preference : Dune_pkg.Version_preference.t option
    ; solver_env : Solver_env.Variables.t option
    ; qualifiers : bool option Solver_env.Qualifiers.t
    ; unset_solver_vars : Package_variable_name.Set.t option
    ; repositories : (Loc.t * Dune_pkg.Pkg_workspace.Repository.Name.t) list
    ; constraints : Dune_lang.Package_dependency.t list
    ; pins : (Loc.t * string) list
    ; depopts : (Loc.t * Package.Name.t) list
    ; solve_for_platforms : Solver_env.Variables.t list option
    }

  let repr =
    Repr.record
      "lock-dir"
      [ Repr.field "loc" Loc.repr ~get:(fun t -> t.loc)
      ; Repr.field "path" Path.Source.repr ~get:(fun t -> t.path)
      ; Repr.field
          "version_preference"
          (Repr.option (Repr.abstract Dune_pkg.Version_preference.to_dyn))
          ~get:(fun t -> t.version_preference)
      ; Repr.field "solver_env" (Repr.option Solver_env.Variables.repr) ~get:(fun t ->
          t.solver_env)
      ; Repr.field
          "qualifiers"
          (Solver_env.Qualifiers.repr (Repr.option Solver_env.Qualifiers.value_repr))
          ~get:(fun t -> t.qualifiers)
      ; Repr.field
          "unset_solver_vars"
          (Repr.option (Repr.abstract Package_variable_name.Set.to_dyn))
          ~get:(fun t -> t.unset_solver_vars)
      ; Repr.field
          "repositories"
          (Repr.list (Repr.abstract Dune_pkg.Pkg_workspace.Repository.Name.to_dyn))
          ~get:(fun t -> List.map t.repositories ~f:snd)
      ; Repr.field
          "constraints"
          (Repr.list (Repr.abstract Dune_lang.Package_dependency.to_dyn))
          ~get:(fun t -> t.constraints)
      ; Repr.field "pins" (Repr.list Repr.string) ~get:(fun t -> List.map t.pins ~f:snd)
      ; Repr.field
          "depopts"
          (Repr.list (Repr.abstract Package.Name.to_dyn))
          ~get:(fun t -> List.map t.depopts ~f:snd)
      ; Repr.field
          "solve_for_platforms"
          (Repr.option (Repr.list Solver_env.Variables.repr))
          ~get:(fun t -> t.solve_for_platforms)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let hash
        { loc
        ; path
        ; version_preference
        ; solver_env
        ; qualifiers
        ; unset_solver_vars
        ; repositories
        ; constraints
        ; pins
        ; depopts
        ; solve_for_platforms
        }
    =
    List.hash
      Int.hash
      [ Loc.hash loc
      ; Path.Source.hash path
      ; Option.hash Dune_pkg.Version_preference.hash version_preference
      ; Option.hash Solver_env.Variables.hash solver_env
      ; Solver_env.Qualifiers.hash (Option.hash Bool.hash) qualifiers
      ; Option.hash
          (fun s ->
             List.hash Package_variable_name.hash (Package_variable_name.Set.to_list s))
          unset_solver_vars
      ; List.hash
          (Tuple.T2.hash Loc.hash Dune_pkg.Pkg_workspace.Repository.Name.hash)
          repositories
      ; List.hash Dune_lang.Package_dependency.hash constraints
      ; List.hash (Tuple.T2.hash Loc.hash String.hash) pins
      ; List.hash (Tuple.T2.hash Loc.hash Package.Name.hash) depopts
      ; Option.hash (List.hash Solver_env.Variables.hash) solve_for_platforms
      ]
  ;;

  let equal
        { loc
        ; path
        ; version_preference
        ; solver_env
        ; qualifiers
        ; unset_solver_vars
        ; repositories
        ; constraints
        ; pins
        ; depopts
        ; solve_for_platforms
        }
        t
    =
    Loc.equal loc t.loc
    && Path.Source.equal path t.path
    && Option.equal
         Dune_pkg.Version_preference.equal
         version_preference
         t.version_preference
    && Option.equal Solver_env.Variables.equal solver_env t.solver_env
    && Solver_env.Qualifiers.equal (Option.equal Bool.equal) qualifiers t.qualifiers
    && Option.equal Package_variable_name.Set.equal unset_solver_vars t.unset_solver_vars
    && List.equal
         (Tuple.T2.equal Loc.equal Dune_pkg.Pkg_workspace.Repository.Name.equal)
         repositories
         t.repositories
    && List.equal Dune_lang.Package_dependency.equal constraints t.constraints
    && List.equal (Tuple.T2.equal Loc.equal String.equal) pins t.pins
    && List.equal (Tuple.T2.equal Loc.equal Package.Name.equal) depopts t.depopts
    && Option.equal
         (List.equal Solver_env.Variables.equal)
         solve_for_platforms
         t.solve_for_platforms
  ;;

  (* The configuration of an empty "lock_dir" stanza. *)
  let default ~loc ~dir =
    { loc
    ; path = Path.Source.relative dir "dune.lock"
    ; solver_env = None
    ; qualifiers = Solver_env.Qualifiers.unset
    ; unset_solver_vars = None
    ; version_preference = None
    ; repositories = List.map default_repositories ~f:(fun d -> loc, Repository.name d)
    ; constraints = []
    ; pins = []
    ; depopts = []
    ; solve_for_platforms = None
    }
  ;;

  let decode ~dir =
    let repositories_of_ordered_set ordered_set =
      Dune_lang.Ordered_set_lang.eval
        ordered_set
        ~parse:(fun ~loc string ->
          loc, Dune_pkg.Pkg_workspace.Repository.Name.parse_string_exn (loc, string))
        ~eq:(fun (_, x) (_, y) -> Dune_pkg.Pkg_workspace.Repository.Name.equal x y)
        ~standard:
          (List.map default_repositories ~f:(fun d -> Loc.none, Repository.name d))
    in
    let decode =
      let+ loc = loc
      and+ path =
        let+ path = field ~default:"dune.lock" "path" string in
        Path.Source.relative dir path
      and+ solver_env = field_o "solver_env" (located Solver_env.Variables.decode)
      and+ qualifiers =
        field_o
          "qualifiers"
          (Dune_lang.Syntax.since Stanza.syntax (3, 26) >>> Solver_env.Qualifiers.decode)
      and+ unset_solver_vars =
        field_o "unset_solver_vars" (repeat (located Package_variable_name.decode))
      and+ version_preference =
        field_o "version_preference" Dune_pkg.Version_preference.decode
      and+ repositories = Dune_lang.Ordered_set_lang.field "repositories"
      and+ constraints =
        field ~default:[] "constraints" (repeat Dune_lang.Package_dependency.decode)
      and+ depopts = field ~default:[] "depopts" (repeat (located Package.Name.decode))
      and+ pins = field ~default:[] "pins" (repeat (located string))
      and+ solve_for_platforms =
        let+ loc, platforms =
          located
          @@ field_o "solve_for_platforms" (repeat (enter Solver_env.Variables.decode))
        in
        match platforms with
        | Some [] ->
          User_error.raise
            ~loc
            [ Pp.text "No platforms were specified for solving dependencies." ]
            ~hints:
              [ Pp.text
                  "Specify at least one platform here, or remove this field to solve for \
                   the default platforms."
              ]
        | _ -> platforms
      in
      let qualifiers =
        Option.iter qualifiers ~f:(fun (_ : bool Solver_env.Qualifiers.t) ->
          List.iter
            [ Package_variable_name.with_test
            ; Package_variable_name.with_doc
            ; Package_variable_name.with_dev_setup
            ]
            ~f:(fun variable ->
              Option.iter solver_env ~f:(fun (loc, solver_env) ->
                if Solver_env.Variables.mem solver_env variable
                then
                  User_error.raise
                    ~loc
                    [ Pp.textf
                        "%S is set both in 'solver_env' and in 'qualifiers', which is \
                         not allowed."
                        (Package_variable_name.to_string variable)
                    ]);
              Option.iter unset_solver_vars ~f:(fun unset_solver_vars ->
                List.iter unset_solver_vars ~f:(fun (loc, variable') ->
                  if Package_variable_name.equal variable variable'
                  then
                    User_error.raise
                      ~loc
                      [ Pp.textf
                          "%S is set in 'qualifiers' and unset in 'unset_solver_vars', \
                           which is not allowed."
                          (Package_variable_name.to_string variable)
                      ]))));
        match qualifiers with
        | None -> Solver_env.Qualifiers.unset
        | Some qualifiers -> Solver_env.Qualifiers.map qualifiers ~f:Option.some
      in
      let solver_env = Option.map solver_env ~f:snd in
      Option.iter solver_env ~f:(fun solver_env ->
        Option.iter
          unset_solver_vars
          ~f:
            (List.iter ~f:(fun (loc, variable) ->
               if Solver_env.Variables.mem solver_env variable
               then
                 User_error.raise
                   ~loc
                   [ Pp.textf
                       "Variable %S appears in both 'solver_env' and 'unset_solver_vars' \
                        which is not allowed."
                       (Package_variable_name.to_string variable)
                   ])));
      let unset_solver_vars =
        Option.map unset_solver_vars ~f:(Package_variable_name.Set.of_list_map ~f:snd)
      in
      { loc
      ; path
      ; solver_env
      ; qualifiers
      ; unset_solver_vars
      ; version_preference
      ; repositories = repositories_of_ordered_set repositories
      ; constraints
      ; pins
      ; depopts
      ; solve_for_platforms
      }
    in
    fields decode
  ;;

  let combined_solver_env t ~dune_version ~current_system =
    Solver_env.combine
      ~dune_version
      ~current_system
      ~context:(Option.bind t ~f:(fun t -> t.solver_env))
      ~qualifiers:
        (match t with
         | None -> Solver_env.Qualifiers.unset
         | Some t -> t.qualifiers)
      ~unset:(Option.bind t ~f:(fun t -> t.unset_solver_vars))
  ;;
end

module Tool_group = struct
  type inherit_ =
    { context : Loc.t * Context_name.t
    ; shared_packages : (Loc.t * Package.Name.t) list option
    }

  type lock_dir =
    | Lock_dir of Lock_dir.t
    | Inherit of inherit_

  type tool =
    { dependency : Dune_lang.Package_dependency.t
    ; executables : (Loc.t * string) list
    }

  type t =
    { loc : Loc.t
    ; name : name
    ; tools : (Loc.t * tool) list
    ; lock_dir : lock_dir
    }

  and name =
    { implicit : bool
    ; loc : Loc.t
    ; name : Dune_pkg.Tool_name.t
    }

  let name { name = { name; _ }; _ } = name

  let usable_from { lock_dir; _ } context =
    match lock_dir with
    | Lock_dir _ -> true
    | Inherit { context = _, inherited; _ } -> Context_name.equal inherited context
  ;;

  let inherit_repr =
    Repr.record
      "inherit"
      [ Repr.field "context" (Repr.abstract Context_name.to_dyn) ~get:(fun t ->
          snd t.context)
      ; Repr.field
          "shared_packages"
          (Repr.option (Repr.list (Repr.abstract Package.Name.to_dyn)))
          ~get:(fun t -> Option.map t.shared_packages ~f:(List.map ~f:snd))
      ]
  ;;

  let tool_repr =
    Repr.record
      "tool"
      [ Repr.field
          "dependency"
          (Repr.abstract Dune_lang.Package_dependency.to_dyn)
          ~get:(fun t -> t.dependency)
      ; Repr.field "executables" (Repr.list Repr.string) ~get:(fun t ->
          List.map t.executables ~f:snd)
      ]
  ;;

  let repr =
    Repr.record
      "tool-group"
      [ Repr.field "loc" Loc.repr ~get:(fun t -> t.loc)
      ; Repr.field "name" (Repr.abstract Dune_pkg.Tool_name.to_dyn) ~get:(fun t -> name t)
      ; Repr.field "tools" (Repr.list tool_repr) ~get:(fun t -> List.map t.tools ~f:snd)
      ; Repr.field
          "lock_dir"
          (Repr.variant
             "lock_dir"
             [ Repr.case "Lock_dir" Lock_dir.repr ~proj:(function
                 | Lock_dir lock_dir -> Some lock_dir
                 | Inherit _ -> None)
             ; Repr.case "Inherit" inherit_repr ~proj:(function
                 | Inherit inherit_ -> Some inherit_
                 | Lock_dir _ -> None)
             ])
          ~get:(fun t -> t.lock_dir)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let hash_inherit { context; shared_packages } =
    Tuple.T2.hash
      (Tuple.T2.hash Loc.hash Context_name.hash)
      (Option.hash (List.hash (Tuple.T2.hash Loc.hash Package.Name.hash)))
      (context, shared_packages)
  ;;

  let name_hash { implicit; loc; name } =
    Tuple.T3.hash Bool.hash Loc.hash Dune_pkg.Tool_name.hash (implicit, loc, name)
  ;;

  let hash_lock_dir = function
    | Lock_dir ld -> Tuple.T2.hash Int.hash Lock_dir.hash (0, ld)
    | Inherit inh -> Tuple.T2.hash Int.hash hash_inherit (1, inh)
  ;;

  let tool_hash { dependency; executables } =
    Tuple.T2.hash
      Dune_lang.Package_dependency.hash
      (List.hash (Tuple.T2.hash Loc.hash String.hash))
      (dependency, executables)
  ;;

  let hash { loc; name; tools; lock_dir } =
    Tuple.T2.hash
      (Tuple.T2.hash Loc.hash name_hash)
      (Tuple.T2.hash (List.hash (Tuple.T2.hash Loc.hash tool_hash)) hash_lock_dir)
      ((loc, name), (tools, lock_dir))
  ;;

  let equal_inherit { context; shared_packages } t =
    Tuple.T2.equal Loc.equal Context_name.equal context t.context
    && Option.equal
         (List.equal (Tuple.T2.equal Loc.equal Package.Name.equal))
         shared_packages
         t.shared_packages
  ;;

  let name_equal { implicit; loc; name } t =
    Bool.equal implicit t.implicit
    && Loc.equal loc t.loc
    && Dune_pkg.Tool_name.equal name t.name
  ;;

  let tool_equal { dependency; executables } t =
    Dune_lang.Package_dependency.equal dependency t.dependency
    && List.equal (Tuple.T2.equal Loc.equal String.equal) executables t.executables
  ;;

  let equal { loc; name; tools; lock_dir } t =
    Loc.equal loc t.loc
    && name_equal name t.name
    && List.equal (Tuple.T2.equal Loc.equal tool_equal) tools t.tools
    &&
    match lock_dir, t.lock_dir with
    | Lock_dir a, Lock_dir b -> Lock_dir.equal a b
    | Inherit a, Inherit b -> equal_inherit a b
    | _ -> false
  ;;

  (* A package, as in [depends], with the executables it provides, in any
     order: [(<name> <constraint>? (executables <exe> ...)?)]. *)
  let decode_tool =
    peek_exn
    >>= function
    | List _ ->
      enter
        (let+ name = Dune_lang.Package_name.decode
         and+ constraints, executables =
           let+ items =
             repeat
               (peek_exn
                >>= function
                | List (_, Atom (_, A "executables") :: _) ->
                  let+ executables =
                    located (enter (keyword "executables" >>> repeat (located string)))
                  in
                  Either.Right executables
                | _ ->
                  let+ constraint_ = located Dune_lang.Package_constraint.decode in
                  Either.Left constraint_)
           in
           List.partition_map items ~f:Fun.id
         in
         let constraint_ =
           match constraints with
           | [] -> None
           | [ (_, constraint_) ] -> Some constraint_
           | _ :: (loc, _) :: _ ->
             User_error.raise ~loc [ Pp.text "A tool may have only one constraint." ]
         and executables =
           match executables with
           | [] -> []
           | [ (_, executables) ] -> executables
           | _ :: (loc, _) :: _ ->
             User_error.raise
               ~loc
               [ Pp.text "A tool may have only one \"executables\" field." ]
         in
         { dependency = { name; constraint_ }; executables })
    | _ ->
      let+ dependency = Dune_lang.Package_dependency.decode in
      { dependency; executables = [] }
  ;;

  let decode ~dir =
    fields
      (let+ loc = loc
       and+ name = field_o "name" Dune_pkg.Tool_name.decode_loc
       and+ tools =
         let+ loc, tools = located @@ field "tools" (repeat (located decode_tool)) in
         if List.is_empty tools
         then
           User_error.raise
             ~loc
             [ Pp.text "A tool group must declare at least one tool." ];
         tools
       and+ lock_dir =
         fields_mutually_exclusive
           ~default:None
           [ ( "lock_dir"
             , let+ lock_dir = Lock_dir.decode ~dir in
               Some (Lock_dir lock_dir) )
           ; ( "inherit"
             , fields
                 (let+ context = field "context" (located Context_name.decode)
                  and+ shared_packages =
                    let+ loc, shared_packages =
                      located
                      @@ field_o "shared_packages" (repeat (located Package.Name.decode))
                    in
                    Option.map shared_packages ~f:(fun packages ->
                      if List.is_empty packages
                      then
                        User_error.raise
                          ~loc
                          [ Pp.text "No packages were specified to share." ]
                          ~hints:
                            [ Pp.text
                                "Name at least one package here, or remove the field to \
                                 reuse the context's packages where possible."
                            ];
                      packages)
                  in
                  Some (Inherit { context; shared_packages })) )
           ]
       in
       let lock_dir =
         match lock_dir with
         | Some lock_dir -> lock_dir
         | None -> Lock_dir (Lock_dir.default ~loc ~dir)
       in
       let name =
         match name with
         | Some (loc, name) -> { implicit = false; loc; name }
         | None ->
           (match tools with
            | [ (loc, { dependency = { name; _ }; _ }) ] ->
              { implicit = true; loc; name = Dune_pkg.Tool_name.of_package_name name }
            | _ ->
              User_error.raise
                ~loc
                [ Pp.text "A tool group with several tools must have a (name ...) field."
                ])
       in
       { loc; name; tools; lock_dir })
  ;;
end

(* workspace files use the same version numbers as dune-project files for
   simplicity *)
let syntax = Stanza.syntax

let env_field, env_field_lazy =
  let make f g =
    field "env" ~default:(f None)
    @@ g
    @@ let+ () = Dune_lang.Syntax.since syntax (1, 1)
       and+ version = Dune_lang.Syntax.get_exn syntax
       and+ loc = loc
       and+ s = Dune_env.decode in
       let s =
         let minimum_version = 3, 2 in
         if version >= minimum_version
         then s
         else (
           match List.find_map s.rules ~f:(fun (_, config) -> config.binaries) with
           | None -> s
           | Some _ (* CR-someday rgrinberg: the location should come from this field *)
             ->
             let message =
               User_message.make
                 ~loc
                 [ Pp.text
                     (Dune_lang.Syntax.Error_msg.since
                        syntax
                        minimum_version
                        ~what:"\"binaries\" in an \"env\" stanza in a dune-workspace file")
                 ]
             in
             Dune_env.add_warning ~message s |> Dune_env.add_error ~message)
       in
       match
         List.find_map s.rules ~f:(fun (_, config) ->
           Option.bind config.binaries ~f:File_binding.Unexpanded.L.find_pform)
       with
       | None -> Some s
       | Some loc ->
         (* CR-someday rgrinberg: why do we forbid variables here?. *)
         User_error.raise
           ~loc
           [ Pp.text
               "Variables are not supported in \"binaries\" in an \"env\" stanza in a \
                dune-workspace file."
           ]
  in
  make Fun.id Fun.id, make Lazy.from_val lazy_
;;

module Lock_dir_selection = struct
  type t =
    | Name of string
    | Cond of Dune_lang.Cond.t

  let repr =
    Repr.variant
      "lock-dir-selection"
      [ Repr.case "Name" Repr.string ~proj:(function
          | Name name -> Some name
          | Cond _ -> None)
      ; Repr.case "Cond" (Repr.abstract Dune_lang.Cond.to_dyn) ~proj:(function
          | Cond cond -> Some cond
          | Name _ -> None)
      ]
  ;;

  let decode =
    enter
      (let+ () = keyword "cond"
       and+ cond = Dune_lang.Cond.decode in
       Cond cond)
    <|> let+ name = string in
        Name name
  ;;

  let equal a b =
    match a, b with
    | Name a, Name b -> String.equal a b
    | Cond a, Cond b -> Dune_lang.Cond.equal a b
    | _ -> false
  ;;

  let hash = function
    | Name name -> Tuple.T2.hash Int.hash String.hash (0, name)
    | Cond _ -> 1
  ;;

  let eval t ~dir ~f =
    let open Memo.O in
    match t with
    | Name name -> Path.Source.relative dir name |> Memo.return
    | Cond cond ->
      let+ value = Cond_expand.eval cond ~dir:(Path.source dir) ~f in
      (match (value : Value.t option) with
       | None ->
         User_error.raise
           ~loc:cond.loc
           [ Pp.text "None of the conditions matched so no lockdir could be chosen." ]
       | Some ((String _ | Jobs _) as value) ->
         Path.Source.relative dir (Value.to_string value ~dir:(Path.source dir))
       | Some (Dir p | Path p) ->
         Path.reach ~from:(Path.source dir) p |> Path.Source.of_string)
  ;;
end

module Context = struct
  module Target = struct
    type named =
      { name : Context_name.t
      ; target_exec : (string * string list) option
      }

    type t =
      | Native
      | Named of named

    let equal x y =
      match x, y with
      | Native, Native -> true
      | Native, _ | _, Native -> false
      | Named x, Named y -> Context_name.equal x.name y.name
    ;;

    let hash = function
      | Native -> 0
      | Named x -> Tuple.T2.hash Int.hash Context_name.hash (1, x.name)
    ;;

    let t =
      let open Dune_lang.Decoder in
      peek
      >>= function
      | Some (List _) ->
        enter
          (fields
             (let+ name = field "name" Context_name.decode
              and+ target_exec =
                field_o
                  "target_exec"
                  (Dune_lang.Syntax.since Stanza.syntax (3, 22)
                   >>>
                   let+ prog = string
                   and+ args = repeat string in
                   prog, args)
              in
              match Context_name.to_string name, target_exec with
              | "native", Some _ ->
                User_error.raise
                  [ Pp.text "Native target cannot have target_exec specified" ]
              | "native", None -> Native
              | _ -> Named { name; target_exec }))
      | _ ->
        let+ context_name = Context_name.decode in
        (match Context_name.to_string context_name with
         | "native" -> Native
         | _ -> Named { name = context_name; target_exec = None })
    ;;

    let target_exec_repr =
      Repr.view (Repr.list Repr.string) ~to_:(fun (prog, args) -> prog :: args)
    ;;

    let named_repr =
      Repr.record
        "Named"
        [ Repr.field "name" (Repr.abstract Context_name.to_dyn) ~get:(fun t -> t.name)
        ; Repr.field "target_exec" (Repr.option target_exec_repr) ~get:(fun t ->
            t.target_exec)
        ]
    ;;

    let repr =
      Repr.variant
        "target"
        [ Repr.case0 "Native" ~test:(function
            | Native -> true
            | Named _ -> false)
        ; Repr.case "Named" named_repr ~proj:(function
            | Named named -> Some named
            | Native -> None)
        ]
    ;;

    let add ts x =
      match x with
      | None -> ts
      | Some t -> if List.mem ts t ~equal then ts else ts @ [ t ]
    ;;
  end

  module Merlin = struct
    type t =
      | Selected
      | Rules_only
      | Not_selected

    let repr =
      Repr.variant
        "merlin"
        [ Repr.case0 "Selected" ~test:(function
            | Selected -> true
            | Rules_only | Not_selected -> false)
        ; Repr.case0 "Rules_only" ~test:(function
            | Rules_only -> true
            | Selected | Not_selected -> false)
        ; Repr.case0 "Not_selected" ~test:(function
            | Not_selected -> true
            | Selected | Rules_only -> false)
        ]
    ;;

    let to_dyn = Repr.to_dyn repr

    include Repr.Poly (struct
        type nonrec t = t

        let repr = repr
      end)
  end

  module Cms_cmt_dependency = struct
    type t =
      | No_dependency
      | Depends_on_cms
      | Depends_on_cmt

    let repr =
      Repr.variant
        "cms-cmt-dependency"
        [ Repr.case0 "No_dependency" ~test:(function
            | No_dependency -> true
            | Depends_on_cms | Depends_on_cmt -> false)
        ; Repr.case0 "Depends_on_cms" ~test:(function
            | Depends_on_cms -> true
            | No_dependency | Depends_on_cmt -> false)
        ; Repr.case0 "Depends_on_cmt" ~test:(function
            | Depends_on_cmt -> true
            | No_dependency | Depends_on_cms -> false)
        ]
    ;;

    let to_dyn = Repr.to_dyn repr

    include Repr.Poly (struct
        type nonrec t = t

        let repr = repr
      end)

    let decode =
      enum [ "none", No_dependency; "cms", Depends_on_cms; "cmt", Depends_on_cmt ]
    ;;
  end

  module Common = struct
    type t =
      { loc : Loc.t
      ; profile : Profile.t
      ; targets : Target.t list
      ; env : Dune_env.t option
      ; toolchain : Context_name.t option
      ; name : Context_name.t
      ; host_context : Context_name.t option
      ; paths : (string * Ordered_set_lang.t) list
      ; dynamically_linked_foreign_archives : bool
      ; instrument_with : Lib_name.t list
      ; merlin : Merlin.t
      ; cms_cmt_dependency : Cms_cmt_dependency.t
      }

    let repr =
      Repr.record
        "common"
        [ Repr.field "name" (Repr.abstract Context_name.to_dyn) ~get:(fun t -> t.name)
        ; Repr.field "targets" (Repr.list Target.repr) ~get:(fun t -> t.targets)
        ; Repr.field
            "host_context"
            (Repr.option (Repr.abstract Context_name.to_dyn))
            ~get:(fun t -> t.host_context)
        ]
    ;;

    let equal
          { loc = _
          ; profile
          ; targets
          ; env
          ; toolchain
          ; name
          ; host_context
          ; paths
          ; dynamically_linked_foreign_archives
          ; instrument_with
          ; merlin
          ; cms_cmt_dependency
          }
          t
      =
      Profile.equal profile t.profile
      && List.equal Target.equal targets t.targets
      && Option.equal Dune_env.equal env t.env
      && Option.equal Context_name.equal toolchain t.toolchain
      && Context_name.equal name t.name
      && Option.equal Context_name.equal host_context t.host_context
      && List.equal (Tuple.T2.equal String.equal Ordered_set_lang.equal) paths t.paths
      && Bool.equal
           dynamically_linked_foreign_archives
           t.dynamically_linked_foreign_archives
      && List.equal Lib_name.equal instrument_with t.instrument_with
      && Merlin.equal merlin t.merlin
      && Cms_cmt_dependency.equal cms_cmt_dependency t.cms_cmt_dependency
    ;;

    let hash
          { loc = _
          ; profile
          ; targets
          ; env
          ; toolchain
          ; name
          ; host_context
          ; paths
          ; dynamically_linked_foreign_archives
          ; instrument_with
          ; merlin
          ; cms_cmt_dependency
          }
      =
      List.hash
        Int.hash
        [ String.hash (Profile.to_string profile)
        ; List.hash Target.hash targets
        ; Option.hash Dune_env.hash env
        ; Option.hash Context_name.hash toolchain
        ; Context_name.hash name
        ; Option.hash Context_name.hash host_context
        ; List.hash (fun (k, _) -> String.hash k) paths
        ; Bool.hash dynamically_linked_foreign_archives
        ; List.hash Lib_name.hash instrument_with
        ; Merlin.hash merlin
        ; Cms_cmt_dependency.hash cms_cmt_dependency
        ]
    ;;

    let decode =
      let+ env = env_field
      and+ targets = field "targets" (repeat Target.t) ~default:[ Target.Native ]
      and+ profile = field_o "profile" Profile.decode
      and+ host_context =
        field_o "host" (Dune_lang.Syntax.since syntax (1, 10) >>> Context_name.decode)
      and+ toolchain =
        field_o "toolchain" (Dune_lang.Syntax.since syntax (1, 5) >>> Context_name.decode)
      and+ dynamically_linked_foreign_archives =
        let+ disable =
          field
            ~default:false
            "disable_dynamically_linked_foreign_archives"
            (Dune_lang.Syntax.since syntax (2, 0) >>> bool)
        in
        not disable
      and+ paths =
        let f l =
          match
            Env.Map.of_list_map l ~f:(fun ((loc, s), _) -> Env.Var.of_string s, loc)
          with
          | Ok _ -> List.map ~f:(fun ((_, s), x) -> s, x) l
          | Error (var, _, ((loc, _), _)) ->
            User_error.raise
              ~loc
              [ Pp.textf
                  "the variable %S can appear at most once in this stanza."
                  (Env.Var.to_string var)
              ]
        in
        field
          "paths"
          ~default:[]
          (Dune_lang.Syntax.since Stanza.syntax (1, 12)
           >>> map ~f (repeat (pair (located string) Ordered_set_lang.decode)))
      and+ instrument_with =
        field_o
          "instrument_with"
          (Dune_lang.Syntax.since syntax (2, 7) >>> repeat Lib_name.decode)
      and+ loc = loc
      and+ merlin = field_b "merlin"
      and+ generate_merlin_rules =
        field_b
          ~check:(Dune_lang.Syntax.since Stanza.syntax (3, 16))
          "generate_merlin_rules"
      and+ cms_cmt_dependency =
        field
          "cms_cmt_dependency"
          ~default:Cms_cmt_dependency.No_dependency
          (Dune_lang.Syntax.since Dune_lang.Oxcaml.syntax (0, 1)
           >>> Cms_cmt_dependency.decode)
      in
      fun ~profile_default ~instrument_with_default ->
        let profile = Option.value profile ~default:profile_default in
        let instrument_with =
          Option.value instrument_with ~default:instrument_with_default
        in
        Option.iter host_context ~f:(fun _ ->
          match targets with
          | [ Target.Native ] -> ()
          | _ ->
            User_error.raise
              ~loc
              [ Pp.text "`targets` and `host` options cannot be used in the same context."
              ]);
        { targets
        ; profile
        ; loc
        ; env
        ; name = Context_name.default
        ; host_context
        ; toolchain
        ; paths
        ; dynamically_linked_foreign_archives
        ; instrument_with
        ; merlin =
            (match merlin with
             | true -> Selected
             | false ->
               (match generate_merlin_rules with
                | true -> Rules_only
                | false -> Not_selected))
        ; cms_cmt_dependency
        }
    ;;
  end

  module Opam = struct
    type t =
      { base : Common.t
      ; switch : Opam_switch.t
      }

    let repr =
      Repr.record
        "opam"
        [ Repr.field "base" Common.repr ~get:(fun t -> t.base)
        ; Repr.field "switch" (Repr.abstract Opam_switch.to_dyn) ~get:(fun t -> t.switch)
        ]
    ;;

    let equal { base; switch } t =
      Common.equal base t.base && Opam_switch.equal switch t.switch
    ;;

    let hash { base; switch = { Opam_switch.switch; root } } =
      Tuple.T3.hash Common.hash String.hash (Option.hash String.hash) (base, switch, root)
    ;;

    let name_hint_opt name =
      if String.starts_with ~prefix:"/" name
      then (
        let context_name = Filename.basename name in
        Some [ Pp.textf "(name %s) would be a valid context name" context_name ])
      else None
    ;;

    let decode =
      let+ loc_switch, switch = field "switch" (located string)
      and+ name = field_o "name" Context_name.decode
      and+ root = field_o "root" string
      and+ base = Common.decode in
      fun ~profile_default ~instrument_with_default ~x ->
        let base = base ~profile_default ~instrument_with_default in
        let name =
          match name with
          | Some s -> s
          | None ->
            (match Context_name.of_string_opt switch with
             | Some s -> s
             | None ->
               User_error.raise
                 ~loc:loc_switch
                 ?hints:(name_hint_opt switch)
                 [ Pp.textf
                     "The name generated from this switch can not be used as a context \
                      name. Please use (name) to disambiguate."
                 ])
        in
        let base = { base with targets = Target.add base.targets x; name } in
        let switch = { Opam_switch.switch; root } in
        { base; switch }
    ;;
  end

  module Default = struct
    type t =
      { base : Common.t
      ; lock_dir : Lock_dir_selection.t option
      }

    let repr =
      Repr.record
        "default"
        [ Repr.field "base" Common.repr ~get:(fun t -> t.base)
        ; Repr.field "lock_dir" (Repr.option Lock_dir_selection.repr) ~get:(fun t ->
            t.lock_dir)
        ]
    ;;

    let decode =
      let+ common = Common.decode
      and+ name =
        field_o "name" (Dune_lang.Syntax.since syntax (1, 10) >>> Context_name.decode)
      and+ lock_dir =
        (* TODO
           1. guard before version check before releasing
           2. allow external paths
        *)
        field_o "lock_dir" Lock_dir_selection.decode
      in
      fun ~profile_default ~instrument_with_default ~x ->
        let common = common ~profile_default ~instrument_with_default in
        let name = Option.value ~default:common.name name in
        let base = { common with targets = Target.add common.targets x; name } in
        { base; lock_dir }
    ;;

    let equal { base; lock_dir } t =
      Common.equal base t.base
      && Option.equal Lock_dir_selection.equal lock_dir t.lock_dir
    ;;

    let hash { base; lock_dir } =
      Tuple.T2.hash Common.hash (Option.hash Lock_dir_selection.hash) (base, lock_dir)
    ;;
  end

  type t =
    | Default of Default.t
    | Opam of Opam.t

  let hash = function
    | Default d -> Tuple.T2.hash Int.hash Default.hash (0, d)
    | Opam o -> Tuple.T2.hash Int.hash Opam.hash (1, o)
  ;;

  let repr =
    Repr.variant
      "context"
      [ Repr.case "Default" Default.repr ~proj:(function
          | Default d -> Some d
          | Opam _ -> None)
      ; Repr.case "Opam" Opam.repr ~proj:(function
          | Opam o -> Some o
          | Default _ -> None)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let equal x y =
    match x, y with
    | Default x, Default y -> Default.equal x y
    | Opam x, Opam y -> Opam.equal x y
    | _, _ -> false
  ;;

  let base = function
    | Default x -> x.base
    | Opam x -> x.base
  ;;

  let loc t = (base t).loc

  let host_context = function
    | Default { base = { host_context; _ }; _ } | Opam { base = { host_context; _ }; _ }
      -> host_context
  ;;

  let decode =
    sum
      [ ( "default"
        , let+ f = fields Default.decode in
          fun ~profile_default ~instrument_with_default ~x ->
            Default (f ~profile_default ~instrument_with_default ~x) )
      ; ( "opam"
        , let+ f = fields Opam.decode in
          fun ~profile_default ~instrument_with_default ~x ->
            Opam (f ~profile_default ~instrument_with_default ~x) )
      ]
  ;;

  let env t = (base t).env
  let name t = (base t).name
  let targets t = (base t).targets

  let all_names t : Context_name.t Nonempty_list.t =
    let n = name t in
    n
    :: List.filter_map (targets t) ~f:(function
      | Native -> None
      | Named { name; _ } -> Some (Context_name.target n ~toolchain:name))
  ;;

  let default ~x ~profile ~instrument_with =
    Default
      { lock_dir = None
      ; base =
          { loc = Loc.of_pos __POS__
          ; targets = [ Option.value x ~default:Target.Native ]
          ; profile = Option.value profile ~default:Profile.default
          ; name = Context_name.default
          ; host_context = None
          ; env = None
          ; toolchain = None
          ; paths = []
          ; dynamically_linked_foreign_archives = true
          ; instrument_with = Option.value instrument_with ~default:[]
          ; merlin = Not_selected
          ; cms_cmt_dependency = Cms_cmt_dependency.No_dependency
          }
      }
  ;;

  let build_contexts t =
    Nonempty_list.to_list_map (all_names t) ~f:(fun name -> Build_context.create ~name)
  ;;
end

type t =
  { merlin_context : Context_name.t option
  ; contexts : Context.t list
  ; env : Dune_env.t option
  ; config : Dune_config.t
  ; repos : Dune_pkg.Pkg_workspace.Repository.t list
  ; lock_dirs : Lock_dir.t list
  ; dir : Path.Source.t
  ; pins : Pin_stanza.Workspace.t
  ; tool_groups : Tool_group.t list
  }

let repr =
  Repr.record
    "workspace"
    [ Repr.field
        "merlin_context"
        (Repr.option (Repr.abstract Context_name.to_dyn))
        ~get:(fun t -> t.merlin_context)
    ; Repr.field "contexts" (Repr.list Context.repr) ~get:(fun t -> t.contexts)
    ; Repr.field "env" (Repr.option (Repr.abstract Dune_env.to_dyn)) ~get:(fun t -> t.env)
    ; Repr.field "config" (Repr.abstract Dune_config.to_dyn) ~get:(fun t -> t.config)
    ; Repr.field
        "repos"
        (Repr.list (Repr.abstract Repository.to_dyn))
        ~get:(fun t -> t.repos)
    ; Repr.field "solver" (Repr.list Lock_dir.repr) ~get:(fun t -> t.lock_dirs)
    ; Repr.field "dir" Path.Source.repr ~get:(fun t -> t.dir)
    ; Repr.field "pins" (Repr.abstract Pin_stanza.Workspace.to_dyn) ~get:(fun t -> t.pins)
    ; Repr.field "tool_groups" (Repr.list Tool_group.repr) ~get:(fun t -> t.tool_groups)
    ]
;;

let to_dyn = Repr.to_dyn repr

let equal
      { merlin_context; contexts; env; config; repos; lock_dirs; dir; pins; tool_groups }
      w
  =
  Option.equal Context_name.equal merlin_context w.merlin_context
  && List.equal Context.equal contexts w.contexts
  && Option.equal Dune_env.equal env w.env
  && Dune_config.equal config w.config
  && List.equal Repository.equal repos w.repos
  && List.equal Lock_dir.equal lock_dirs w.lock_dirs
  && Path.Source.equal dir w.dir
  && Pin_stanza.Workspace.equal pins w.pins
  && List.equal Tool_group.equal tool_groups w.tool_groups
;;

let hash
      { merlin_context; contexts; env; config; repos; lock_dirs; dir; pins; tool_groups }
  =
  Poly.hash
    ( Option.hash Context_name.hash merlin_context
    , List.hash Context.hash contexts
    , Option.hash Dune_env.hash env
    , Dune_config.hash config
    , List.hash Repository.hash repos
    , List.hash Lock_dir.hash lock_dirs
    , Path.Source.hash dir
    , Pin_stanza.Workspace.hash pins
    , List.hash Tool_group.hash tool_groups )
;;

let builtin_tool_locks_basename = ".dev-tools.locks"

(* These paths only identify the stanza: the lock directories of tools are
   targets. They are compared as absolute paths because the build directory may
   be given as one. *)
let configures_builtin_tool { Lock_dir.path; _ } =
  match Path.Source.parent path with
  | None -> false
  | Some parent ->
    String.equal
      (Path.to_absolute_filename (Path.source parent))
      (Path.to_absolute_filename
         (Path.relative Path.build_dir builtin_tool_locks_basename))
;;

let project_lock_dirs t =
  List.filter t.lock_dirs ~f:(fun lock_dir -> not (configures_builtin_tool lock_dir))
;;

let pkg_enabled ({ config; _ } as t) =
  match config.pkg_enabled with
  | Set (_, `Enabled) -> true
  | Set (_, `Disabled) -> false
  | Unset ->
    (* CR-someday Alizter: Use the active lock directory instead of detecting lock
       directories in the source tree. *)
    let exists path = Fpath.exists (Path.Source.to_string path) in
    exists Path.Source.(relative root "dune.lock")
    || List.exists (project_lock_dirs t) ~f:(fun (lock_dir : Lock_dir.t) ->
      exists lock_dir.path)
;;

let source_path_of_lock_dir_path path =
  match (path : Path.t) with
  | In_source_tree s -> s
  | In_build_dir b ->
    (match Path.Build.explode b |> Filename.L.to_string with
     | _ :: _ :: ".lock" :: (_ :: _ as lock_dir_segs) ->
       Path.Source.L.relative Path.Source.root lock_dir_segs
     | components ->
       Code_error.raise
         "Unsupported build path"
         [ "dir", Path.Build.to_dyn b; "components", Dyn.(list string) components ])
  | External e ->
    Code_error.raise "Unsupported external path" [ "path", Path.External.to_dyn e ]
;;

let find_lock_dir t path =
  let path = source_path_of_lock_dir_path path in
  List.find t.lock_dirs ~f:(fun lock_dir -> Path.Source.equal lock_dir.path path)
;;

let default_lock_dir t path =
  { Lock_dir.loc = Loc.none
  ; path
  ; version_preference = None
  ; solver_env = None
  ; qualifiers = Solver_env.Qualifiers.unset
  ; unset_solver_vars = None
  ; repositories = List.map t.repos ~f:(fun repo -> Loc.none, Repository.name repo)
  ; constraints = []
  ; pins = []
  ; depopts = []
  ; solve_for_platforms = None
  }
;;

let lock_dir t path =
  match find_lock_dir t path with
  | Some lock_dir -> lock_dir
  | None -> default_lock_dir t (source_path_of_lock_dir_path path)
;;

let builtin_tool_lock_dir t name =
  let name = Dune_pkg.Tool_name.to_string name in
  match
    List.find t.lock_dirs ~f:(fun lock_dir ->
      configures_builtin_tool lock_dir
      && String.equal (Path.Source.basename lock_dir.path |> Filename.to_string) name)
  with
  | Some lock_dir -> lock_dir
  | None ->
    Path.Source.L.relative Path.Source.root [ builtin_tool_locks_basename; name ]
    |> default_lock_dir t
;;

module Clflags = struct
  type t =
    { x : Context_name.t option
    ; profile : Profile.t option
    ; instrument_with : Lib_name.t list option
    ; workspace_file : Path.Outside_build_dir.t option
    ; config_from_command_line : Dune_config.Partial.t
    ; config_from_config_file : Dune_config.Partial.t
    }

  let repr =
    Repr.record
      "clflags"
      [ Repr.field
          "x"
          (Repr.option (Repr.abstract Context_name.to_dyn))
          ~get:(fun t -> t.x)
      ; Repr.field
          "profile"
          (Repr.option (Repr.abstract Profile.to_dyn))
          ~get:(fun t -> t.profile)
      ; Repr.field
          "instrument_with"
          (Repr.option (Repr.list (Repr.abstract Lib_name.to_dyn)))
          ~get:(fun t -> t.instrument_with)
      ; Repr.field
          "workspace_file"
          (Repr.option (Repr.abstract Path.Outside_build_dir.to_dyn))
          ~get:(fun t -> t.workspace_file)
      ; Repr.field
          "config_from_command_line"
          (Repr.abstract Dune_config.Partial.to_dyn)
          ~get:(fun t -> t.config_from_command_line)
      ; Repr.field
          "config_from_config_file"
          (Repr.abstract Dune_config.Partial.to_dyn)
          ~get:(fun t -> t.config_from_config_file)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr
  let t = Fdecl.create to_dyn
  let set v = Fdecl.set t v
  let t () = Fdecl.get t
end

let bad_configuration_check map =
  let find_exn loc name host =
    match Context_name.Map.find map host with
    | Some host_ctx -> host_ctx
    | None ->
      User_error.raise
        ~loc
        [ Pp.textf
            "Undefined host context '%s' for '%s'."
            (Context_name.to_string host)
            (Context_name.to_string name)
        ]
  in
  let check elt =
    Context.host_context elt
    |> Option.iter ~f:(fun host ->
      let name = Context.name elt in
      let loc = Context.loc elt in
      let host_elt = find_exn loc name host in
      Context.host_context host_elt
      |> Option.iter ~f:(fun host_of_host ->
        User_error.raise
          ~loc:(Context.loc host_elt)
          [ Pp.textf
              "Context '%s' is both a host (for '%s') and a target (for '%s')."
              (Context_name.to_string host)
              (Context_name.to_string name)
              (Context_name.to_string host_of_host)
          ]))
  in
  Context_name.Map.iter map ~f:check
;;

let top_sort contexts =
  let key = Context.name in
  let map = Context_name.Map.of_list_map_exn contexts ~f:(fun x -> key x, x) in
  let deps def =
    match Context.host_context def with
    | None -> []
    | Some ctx -> [ Context_name.Map.find_exn map ctx ]
  in
  bad_configuration_check map;
  match Context_name.Top_closure.top_closure ~key ~deps contexts with
  | Ok topo_contexts -> topo_contexts
  | Error _ -> assert false
;;

let create_final_config
      ~config_from_config_file
      ~config_from_command_line
      ~config_from_workspace_file
  =
  let ( ++ ) = Dune_config.superpose in
  Dune_config.default
  ++ config_from_config_file
  ++ config_from_workspace_file
  ++ config_from_command_line
;;

(* We load the configuration in two steps:

   - step1: we eagerly interpret all the bits that are common to the workspace
     file and the user configuration file. The other fields are left under a lazy

   - step2: we force the interpretation of the rest of the fields

   We do that so that we can load only the general configuration part at Dune's
   initialisation time, and report errors that are more specific to OCaml later
   on *)
module Step1 = struct
  type nonrec t =
    { t : t Lazy.t
    ; config : Dune_config.t
    }
end

let check_repos_no_dupes repos =
  match
    Repository.Name.Map.of_list_map repos ~f:(fun repo -> Repository.name repo, repo)
  with
  | Ok _ -> ()
  | Error (name, repo1, repo2) ->
    let loc1, _ = Repository.opam_url repo1 in
    let loc2, _ = Repository.opam_url repo2 in
    User_error.raise
      ~loc:loc2
      [ Pp.textf
          "Repository %S is defined multiple times:"
          (Repository.Name.to_string name)
      ; Pp.enumerate ~f:Loc.pp_file_colon_line [ loc1; loc2 ]
      ]
;;

let check_no_default_repo_redefinition user_defined_repos =
  let default_repo_names =
    Repository.Name.Set.of_list_map default_repositories ~f:Repository.name
  in
  List.iter user_defined_repos ~f:(fun repo ->
    let name = Repository.name repo in
    if Repository.Name.Set.mem default_repo_names name
    then (
      let loc, _ = Repository.opam_url repo in
      User_error.raise
        ~loc
        [ Pp.textf
            "Repository %S is a default repository and cannot be redefined."
            (Repository.Name.to_string name)
        ]))
;;

let check_lock_dirs_no_dupes lock_dirs =
  match
    Path.Source.Map.of_list_map lock_dirs ~f:(fun ({ Lock_dir.path; _ } as ld) ->
      path, ld)
  with
  | Ok _ -> ()
  | Error (path, { Lock_dir.loc = loc1; _ }, { Lock_dir.loc = loc2; _ }) ->
    User_error.raise
      ~loc:loc2
      [ Pp.textf
          "Lock directory %S is defined multiple times:"
          (Path.Source.to_string path)
      ; Pp.enumerate ~f:Loc.pp_file_colon_line [ loc1; loc2 ]
      ]
;;

let check_no_duplicate_tool_group_names (tool_groups : Tool_group.t list) =
  match
    Dune_pkg.Tool_name.Map.of_list_map tool_groups ~f:(fun (group : Tool_group.t) ->
      Tool_group.name group, group.loc)
  with
  | Ok _ -> ()
  | Error
      (name, { Tool_group.loc = loc1; name = name1; _ }, { loc = loc2; name = name2; _ })
    ->
    let hints =
      if name1.implicit || name2.implicit
      then
        [ Pp.text
            "A group without a (name ...) field is named after its tool. Give one of \
             these groups an explicit name."
        ]
      else []
    in
    User_error.raise
      ~hints
      ~loc:loc2
      [ Pp.textf
          "Tool group %S is declared multiple times:"
          (Dune_pkg.Tool_name.to_string name)
      ; Pp.enumerate ~f:Loc.pp_file_colon_line [ loc1; loc2 ]
      ]
;;

(* The same tool may appear in several groups only if those groups
   inherit different contexts. So a tool in a [lock_dir] group may not
   appear in any other group, and two groups inheriting the same context
   may not share a tool. *)
let check_no_duplicate_tools (tool_groups : Tool_group.t list) =
  let check scope tools =
    match
      Package.Name.Map.of_list_map tools ~f:(fun (loc, (tool : Tool_group.tool)) ->
        tool.dependency.name, loc)
    with
    | Ok _ -> ()
    | Error (name, (loc1, _), (loc2, _)) ->
      let where =
        match scope with
        | None -> ""
        | Some context -> sprintf " for context %S" (Context_name.to_string context)
      in
      User_error.raise
        ~loc:loc2
        [ Pp.textf
            "Tool %S is declared multiple times%s:"
            (Package.Name.to_string name)
            where
        ; Pp.enumerate ~f:Loc.pp_file_colon_line [ loc1; loc2 ]
        ]
        ~hints:
          [ Pp.text
              "A tool declared in a lock_dir group may not be declared again. Otherwise \
               a tool may be declared once per inherited context."
          ]
  in
  let inherited, isolated =
    List.partition_map tool_groups ~f:(fun (group : Tool_group.t) ->
      match group.lock_dir with
      | Inherit { context = _, context; _ } -> Left (context, group.tools)
      | Lock_dir _ -> Right group.tools)
  in
  let isolated = List.concat isolated in
  check None isolated;
  Context_name.Map.of_list_multi inherited
  |> Context_name.Map.iteri ~f:(fun context tools ->
    check (Some context) (isolated @ List.concat tools))
;;

let check_tool_groups_contexts contexts (tool_groups : Tool_group.t list) =
  List.iter tool_groups ~f:(fun (group : Tool_group.t) ->
    match group.lock_dir with
    | Lock_dir _ -> ()
    | Inherit { context = loc, name; _ } ->
      (match
         List.find contexts ~f:(fun ctx -> Context_name.equal (Context.name ctx) name)
       with
       | Some (Context.Default _) -> ()
       | Some (Context.Opam _) ->
         User_error.raise
           ~loc
           [ Pp.textf
               "Context %S is an opam context and inheriting from an opam context is not \
                supported."
               (Context_name.to_string name)
           ]
       | None ->
         User_error.raise
           ~loc
           [ Pp.textf "Context %S is not defined." (Context_name.to_string name) ]))
;;

let step1 ~lang_version clflags =
  let { Clflags.x
      ; profile = cl_profile
      ; instrument_with = cl_instrument_with
      ; workspace_file
      ; config_from_command_line
      ; config_from_config_file
      }
    =
    clflags
  in
  let dir =
    match workspace_file with
    | None -> Path.Source.root
    | Some file ->
      (match Path.Outside_build_dir.parent file with
       | None -> assert false
       | Some (External _) ->
         (* CR-someday rgrinberg: not really correct, but we don't support lock
            directories outside the workspace (for now) *)
         Path.Source.root
       | Some (In_source_dir s) -> s)
  in
  let x =
    Option.map x ~f:(fun s -> Context.Target.Named { name = s; target_exec = None })
  in
  let superpose_with_command_line cl field =
    let+ x = field in
    lazy (Option.value cl ~default:(Lazy.force x))
  in
  let* parsing_context =
    Dune_project.parse_workspace_parsing_context ~syntax ~version:lang_version
  in
  Dune_lang.Decoder.set_many parsing_context
  @@
  let* () = Dune_lang.Versioned_file.no_more_lang
  and+ env = env_field_lazy
  and+ profile =
    superpose_with_command_line
      cl_profile
      (field "profile" (lazy_ Profile.decode) ~default:(lazy Profile.default))
  and+ repos = multi_field "repository" (lazy_ Repository.decode)
  and+ instrument_with =
    superpose_with_command_line
      cl_instrument_with
      (field
         "instrument_with"
         (lazy_ (Dune_lang.Syntax.since Stanza.syntax (2, 7) >>> repeat Lib_name.decode))
         ~default:(lazy []))
  and+ config_from_workspace_file = Dune_config.decode_fields_of_workspace_file
  and+ lock_dirs = multi_field "lock_dir" (Lock_dir.decode ~dir)
  and+ tool_groups =
    multi_field "tool_group" (Dune_lang.Unreleased.since () >>> Tool_group.decode ~dir)
  and+ pins = Pin_stanza.Workspace.decode in
  let+ contexts = multi_field "context" (lazy_ Context.decode) in
  let config =
    create_final_config
      ~config_from_workspace_file
      ~config_from_config_file
      ~config_from_command_line
  in
  let t =
    lazy
      (let profile = Lazy.force profile in
       let instrument_with = Lazy.force instrument_with in
       let contexts =
         List.map contexts ~f:(fun f ->
           Lazy.force
             f
             ~profile_default:profile
             ~instrument_with_default:instrument_with
             ~x)
       in
       let defined_names = ref Context_name.Set.empty in
       let env = Lazy.force env in
       let repos =
         let user_defined_repos = List.map ~f:Lazy.force repos in
         check_no_default_repo_redefinition user_defined_repos;
         check_repos_no_dupes user_defined_repos;
         default_repositories @ user_defined_repos
       in
       let merlin_context =
         List.fold_left contexts ~init:None ~f:(fun acc ctx ->
           let name = Context.name ctx in
           if Context_name.Set.mem !defined_names name
           then
             User_error.raise
               ~loc:(Context.loc ctx)
               [ Pp.textf
                   "second definition of build context %S"
                   (Context_name.to_string name)
               ];
           Nonempty_list.iter (Context.all_names ctx) ~f:(fun name ->
             defined_names := Context_name.Set.add !defined_names name);
           match Context.base ctx, acc with
           | { merlin = Selected; _ }, Some _ ->
             User_error.raise
               ~loc:(Context.loc ctx)
               [ Pp.text "you can only have one context for merlin" ]
           | { merlin = Selected; _ }, None -> Some name
           | _ -> acc)
       in
       let contexts =
         match contexts with
         | [] ->
           [ Context.default
               ~x
               ~profile:(Some profile)
               ~instrument_with:(Some instrument_with)
           ]
         | _ -> contexts
       in
       let merlin_context =
         match merlin_context with
         | Some _ -> merlin_context
         | None ->
           if
             List.exists contexts ~f:(function
               | Context.Default _ -> true
               | _ -> false)
           then Some Context_name.default
           else None
       in
       check_lock_dirs_no_dupes lock_dirs;
       check_no_duplicate_tool_group_names tool_groups;
       check_no_duplicate_tools tool_groups;
       check_tool_groups_contexts contexts tool_groups;
       { merlin_context
       ; contexts = top_sort (List.rev contexts)
       ; env
       ; config
       ; repos
       ; lock_dirs
       ; dir
       ; pins
       ; tool_groups
       })
  in
  { Step1.t; config }
;;

let step1 ~lang_version clflags = fields (step1 ~lang_version clflags)

let default clflags =
  let { Clflags.x
      ; profile
      ; instrument_with
      ; workspace_file = _
      ; config_from_command_line
      ; config_from_config_file
      }
    =
    clflags
  in
  let x =
    Option.map x ~f:(fun s -> Context.Target.Named { name = s; target_exec = None })
  in
  let config =
    create_final_config
      ~config_from_config_file
      ~config_from_command_line
      ~config_from_workspace_file:Dune_config.Partial.empty
  in
  { merlin_context = Some Context_name.default
  ; contexts = [ Context.default ~x ~profile ~instrument_with ]
  ; env = None
  ; config
  ; repos = default_repositories
  ; lock_dirs = []
  ; dir = Path.Source.root
  ; pins = Pin_stanza.Workspace.empty
  ; tool_groups = []
  }
;;

let default_step1 clflags =
  let t = default clflags in
  { Step1.t = lazy t; config = t.config }
;;

let load_step1 clflags p =
  Fs_memo.with_lexbuf_from_file p ~f:(fun lb ->
    if Dune_lang.Dune_file_script.eof_reached lb
    then default_step1 clflags
    else
      Dune_lang.Versioned_file.parse_contents syntax lb ~f:(fun lang_version ->
        String_with_vars.set_decoding_env
          (Pform.Env.initial ~stanza:lang_version ~extensions:[])
          (step1 ~lang_version clflags)))
;;

let filename = Filename.dune_workspace

let workspace_step1 =
  let open Memo.O in
  let f () =
    let clflags = Clflags.t () in
    let* workspace_file =
      match clflags.workspace_file with
      | None ->
        let p =
          Path.Outside_build_dir.relative_fname
            (Path.Outside_build_dir.In_source_dir Path.Source.root)
            filename
        in
        let+ exists = Fs_memo.file_exists p in
        Option.some_if exists p
      | Some p ->
        Fs_memo.file_exists p
        >>| (function
         | true -> Some p
         | false ->
           User_error.raise
             [ Pp.textf
                 "Workspace file %s does not exist"
                 (Path.Outside_build_dir.to_string_maybe_quoted p)
             ])
    in
    let clflags = { clflags with workspace_file } in
    match workspace_file with
    | None -> Memo.return (default_step1 clflags)
    | Some p -> load_step1 clflags p
  in
  let memo = Memo.lazy_ ~name:"workspaces-internal" f in
  fun () -> Memo.Lazy.force memo
;;

let workspace_config () =
  let open Memo.O in
  let+ step1 = workspace_step1 () in
  step1.config
;;

let workspace =
  let open Memo.O in
  let f () =
    let+ step1 = workspace_step1 () in
    Lazy.force step1.t
  in
  let memo = Memo.lazy_ ~cutoff:equal ~name:"workspace" f in
  fun () -> Memo.Lazy.force memo
;;

let default_execution_parameters () =
  let open Memo.O in
  let+ t = workspace () in
  Execution_parameters.builtin_default
  |> Execution_parameters.set_action_stdout_on_success t.config.action_stdout_on_success
  |> Execution_parameters.set_action_stderr_on_success t.config.action_stderr_on_success
;;

let build_contexts t = List.concat_map t.contexts ~f:Context.build_contexts
