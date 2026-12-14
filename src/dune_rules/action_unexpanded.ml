open Import

(* So that we can comfortably use both the [Action_builder.O] and [Memo.O]
   monads at the same time. *)
let ( let+! ) = Memo.O.( let+ )
let ( let*! ) = Memo.O.( let* )

let pp_targets targets =
  Pp.enumerate (Targets.all targets) ~f:(fun target ->
    Pp.text (Dpath.describe_target target))
;;

let validate_target_dir ~targets_dir ~loc targets path =
  if Path.Build.(parent_exn path <> targets_dir)
  then
    User_error.raise
      ~loc
      [ Pp.text
          "This action has targets in a different directory than the current one, this \
           is not allowed by dune at the moment:"
      ; pp_targets targets
      ]
;;

module Action_expander : sig
  (* An applicative to help write action expansion. It is similar to
     [Action_builder.With_targets.t] but with some differences. The differences
     are as follow:

     - it allows to "consume" targets, which is required for interpreting
       [diff?]

     - files that are detected as both targets and dependencies are removed from
       the dependency set

     In addition to this, it embeds an expander for easily expanding
     templates. *)

  include Applicative

  (* Disable targets/dependencies inference detection *)
  val no_infer : 'a t -> 'a t
  val chdir : Path.Build.t -> 'a t -> 'a t
  val set_env : var:Env.Var.t -> value:string t -> (value:string -> 'a) t -> 'a t

  val run
    :  'a t
    -> chdir:Path.Build.t
    -> targets_dir:Path.Build.t option
    -> expander:Expander.t
    -> deps:Dep_conf.t Bindings.t
    -> ('a Action_builder.With_targets.t * Copy_line_directive.copy list) Memo.t

  val with_expander : (Expander.t -> 'a t Memo.t) -> 'a t
  val bind_action_builder : 'a t -> f:('a -> 'b Action_builder.t) -> 'b t

  (* String with vars expansion *)
  module E : sig
    val string : String_with_vars.t -> string t
    val strings : String_with_vars.t -> string list t

    (* Evaluate a path in a position of target, such as in [(with-stdout-to
       <target> ...)] *)
    val target : String_with_vars.t -> Path.Build.t t

    val copy
      :  Copy_line_directive.kind
      -> String_with_vars.t
      -> String_with_vars.t
      -> (Path.t * Path.Build.t) t

    (* Evaluate a path in a position of dependency, such as in [(cat <dep>)] *)
    val dep : String_with_vars.t -> Path.t t
    val cat_input : String_with_vars.t -> Path.t list t

    val redirect_cat
      :  String_with_vars.t
      -> String_with_vars.t
      -> (Path.t list * Path.Build.t) t

    (* Evaluate a path in a position of optional dependency, such as in [(diff
       <dep_if_exists> ...)] *)
    val dep_if_exists : String_with_vars.t -> Path.t t

    (** Record a source-tree dependency if this expands to a source directory in
        the current build context. *)
    val source_tree_if_directory : String_with_vars.t -> unit t

    (* Evaluate a path that is neither in a position of target or dependency,
       such as in [(chdir <path> ...)] *)
    val path : String_with_vars.t -> Path.t t

    (* Evaluate a path that "consumes" a target, such as in [(diff? ...
       <file>)] *)
    val consume_file : String_with_vars.t -> Path.Build.t t

    val prog_and_args
      :  force_host:bool
      -> String_with_vars.t
      -> (Action.Prog.t * string list) t

    module At_rule_eval_stage : sig
      (* Expansion that happens at the time the rule is constructed rather than
         at the time the rule is being executed. As a result, the result can be
         used immediately. However, percent forms that introduce action
         dependencies are disallowed. *)
      val path : String_with_vars.t -> f:(Path.t -> 'a t) -> 'a t
      val string : String_with_vars.t -> f:(string -> 'a t) -> 'a t
    end
  end
end = struct
  open Action_builder.O

  type deps = Path.Set.t Action_builder.t

  type collector =
    { file_targets : Loc.t Path.Build.Map.t (** We only infer file targets *)
    ; copies : Copy_line_directive.copy list
    ; deps : deps
    ; deps_if_exist : deps
    }

  type env =
    { expander : Expander.t
    ; infer : bool
    ; dir : Path.Build.t
    ; bindings : Dep_conf_eval.Static_bindings.t Lazy.t
    ; local_env : bool
    }

  type 'a t = env -> collector -> ('a Action_builder.t * collector) Memo.t

  let return x _env acc = Memo.return (Action_builder.return x, acc)

  let with_expander (type a) (f : Expander.t -> a t Memo.t) env acc =
    let open Memo.O in
    let* f = f env.expander in
    f env acc
  ;;

  let bind_action_builder t ~f env acc =
    let+! action, acc = t env acc in
    Action_builder.bind action ~f, acc
  ;;

  let map t ~f env acc =
    let+! b, acc = t env acc in
    Action_builder.map b ~f, acc
  ;;

  let both a b env acc =
    let*! a, acc = a env acc in
    let*! b, acc = b env acc in
    Memo.return (Action_builder.both a b, acc)
  ;;

  let all =
    let rec loop res l env acc =
      match l with
      | [] -> Memo.return (Action_builder.map (Action_builder.all res) ~f:List.rev, acc)
      | t :: l ->
        let*! x, acc = t env acc in
        loop (x :: res) l env acc
    in
    fun l env acc -> loop [] l env acc
  ;;

  let run t ~chdir ~targets_dir ~expander ~deps:rule_deps =
    let deps = Action_builder.return Path.Set.empty in
    let acc =
      { file_targets = Path.Build.Map.empty; copies = []; deps; deps_if_exist = deps }
    in
    let bindings = lazy (Dep_conf_eval.Static_bindings.create rule_deps) in
    let env = { expander; infer = true; dir = chdir; bindings; local_env = false } in
    Memo.map (t env acc) ~f:(fun (b, acc) ->
      let { file_targets; copies; deps; deps_if_exist } = acc in
      (* A file can be inferred as both a dependency and a target, for
         instance:

         {[
           progn (copy a b) (copy b c)
         ]} *)
      let remove_targets =
        let file_targets =
          Path.Build.Map.keys file_targets |> Path.Set.of_list_map ~f:Path.build
        in
        fun deps -> Path.Set.diff deps file_targets
      in
      let deps = deps >>| remove_targets in
      let deps_if_exist = deps_if_exist >>| remove_targets in
      let action_builder_path_set_if_exist deps_if_exist =
        Path.Set.fold deps_if_exist ~init:(Action_builder.return ()) ~f:(fun f acc ->
          acc
          >>> Action_builder.if_file_exists
                f
                ~then_:(Action_builder.path f)
                ~else_:(Action_builder.return ()))
      in
      let targets =
        let file_targets = Path.Build.Set.of_keys file_targets in
        Targets.Files.create file_targets
      in
      Option.iter targets_dir ~f:(fun targets_dir ->
        Path.Build.Map.iteri file_targets ~f:(fun path loc ->
          validate_target_dir ~targets_dir ~loc targets path));
      ( Action_builder.with_targets
          ~targets
          (let+ () = deps >>= Action_builder.path_set
           and+ () = deps_if_exist >>= action_builder_path_set_if_exist
           and+ res = b in
           res)
      , copies ))
  ;;

  let chdir dir t env acc =
    (* We do not change the directory of the expander to make sure payloads are
       interpreted relative to the directory of the dune file where the action
       is written.

       This is because in:

       {v $ cat a/dune

       (rule (alias default) (action (chdir b (run foo %{dep:p})))) v}

       [p] is treated as relative to "a" rather than "a/b".

       Note However that the expansion of %{dep:p} is done relative to the
       current working directory. i.e. [(run foo %{dep:p})] becomes [(run foo
       ../p)] because of the "chdir ..". *)
    t { env with dir } acc
  ;;

  let set_env ~var ~value t env acc =
    let*! value, acc = value env acc in
    let value = Action_builder.memoize ~cutoff:String.equal "env var" value in
    let env =
      { env with
        expander = Expander.set_local_env_var env.expander ~var ~value
      ; local_env = true
      }
    in
    let+! f, acc = t env acc in
    let b =
      let+ f = f
      and+ value = value in
      f ~value
    in
    b, acc
  ;;

  let no_infer t env acc =
    let+! x, { copies; _ } = t { env with infer = false } acc in
    x, { acc with copies }
  ;;

  module O = struct
    let ( let+ ) x f = map x ~f
    let ( and+ ) = both

    let ( >>> ) a b env acc =
      let*! a, acc = a env acc in
      let*! b, acc = b env acc in
      Memo.return (Action_builder.O.( >>> ) a b, acc)
    ;;
  end

  module E = struct
    let loc = String_with_vars.loc

    (* Override [Expander] to make sure to convert paths to strings relative to
       the current working directory rather than the directory of the expander.
       cf comment for [chdir]. *)
    module Expander = struct
      let expand env ~mode template =
        String_expander.Action_builder.expand
          ~dir:(Path.build env.dir)
          ~mode
          template
          ~f:(Expander.expand_pform env.expander)
      ;;

      let expand_path t sw =
        let+ v = expand t ~mode:Single sw in
        Value.to_path_in_build_or_external
          v
          ~error_loc:(String_with_vars.loc sw)
          ~dir:t.dir
      ;;

      let expand_paths t sw =
        let+ v, vs = expand t ~mode:At_least_one sw in
        List.map
          (v :: vs)
          ~f:
            (Value.to_path_in_build_or_external
               ~error_loc:(String_with_vars.loc sw)
               ~dir:t.dir)
      ;;

      let expand_string env sw =
        let+ v = expand env ~mode:Single sw in
        Value.to_string v ~dir:(Path.build env.dir)
      ;;

      let expand_strings env sw =
        let+ v = expand env ~mode:Many sw in
        Value.L.to_strings v ~dir:(Path.build env.dir)
      ;;

      let project = Expander.project
      let artifacts = Expander.artifacts
      let map_exe = Expander.map_exe

      module No_deps = struct
        let expand env ~mode template =
          String_expander.Memo.expand
            ~dir:(Path.build env.dir)
            ~mode
            template
            ~f:(Expander.No_deps.expand_pform env.expander)
        ;;

        let expand_path env sw =
          let+! v = expand env ~mode:Single sw in
          Value.to_path_in_build_or_external
            v
            ~error_loc:(String_with_vars.loc sw)
            ~dir:env.dir
        ;;

        let expand_string env sw =
          let+! v = expand env ~mode:Single sw in
          Value.to_string v ~dir:(Path.build env.dir)
        ;;
      end
    end

    let string sw env acc = Memo.return (Expander.expand_string env sw, acc)
    let strings sw env acc = Memo.return (Expander.expand_strings env sw, acc)
    let path sw env acc = Memo.return (Expander.expand_path env sw, acc)

    module At_rule_eval_stage = struct
      let make ~expand sw ~f env acc =
        let*! x = expand env sw in
        f x env acc
      ;;

      let string sw ~f = make ~expand:Expander.No_deps.expand_string sw ~f
      let path sw ~f = make ~expand:Expander.No_deps.expand_path sw ~f
    end

    let register_deps x ~f env acc =
      Memo.return
        (if not env.infer
         then x, acc
         else (
           let x = Action_builder.memoize "deps" x in
           ( x
           , { acc with
               deps =
                 (let+ x = x
                  and+ set = acc.deps in
                  Path.Set.union set (Path.Set.of_list (f x)))
             } )))
    ;;

    let dep sw env acc =
      let fn = Expander.expand_path env sw in
      register_deps fn ~f:List.singleton env acc
    ;;

    let deps sw env acc =
      let fn = Expander.expand_paths env sw in
      register_deps fn ~f:Fun.id env acc
    ;;

    let dep_if_exists sw env acc =
      Memo.return
        (let fn = Expander.expand_path env sw in
         if not env.infer
         then fn, acc
         else (
           let fn = Action_builder.memoize ~cutoff:Path.equal "dep_if_exists" fn in
           ( fn
           , { acc with
               deps_if_exist =
                 (let+ fn = fn
                  and+ set = acc.deps_if_exist in
                  Path.Set.add set fn)
             } )))
    ;;

    let source_tree_if_directory sw env acc =
      let build =
        let open Action_builder.O in
        let* path = Expander.expand_path env sw in
        match Path.extract_build_context_dir path with
        | None -> Action_builder.return ()
        | Some _ ->
          let deps =
            let open Memo.O in
            let+ deps, _files = Source_deps.files path in
            deps, ()
          in
          Action_builder.dyn_memo_deps deps
      in
      Memo.return (build, acc)
    ;;

    let add_or_remove_target ~what ~f sw env acc =
      if not env.infer
      then
        Memo.return
          ( (let+ p = Expander.expand_path env sw in
             Expander0.as_in_build_dir ~what ~loc:(loc sw) p)
          , acc )
      else
        let+! p = Expander.No_deps.expand_path env sw in
        let loc = loc sw in
        let p = Expander0.as_in_build_dir p ~what ~loc in
        Action_builder.return p, { acc with file_targets = f acc.file_targets p loc }
    ;;

    let consume_file =
      add_or_remove_target ~what:"File" ~f:(fun map p _loc -> Path.Build.Map.remove map p)
    ;;

    let target = add_or_remove_target ~what:"Target" ~f:Path.Build.Map.set

    (* Collecting deps skips building a [%{dep:...}], but even a [No_deps]
       expansion can read generated files. Only inspect simple bindings. *)
    let known_path env sw =
      let module Bindings = Dep_conf_eval.Static_bindings in
      (not (String_with_vars.has_pforms sw))
      || List.for_all (String_with_vars.parts sw) ~f:(function
        | `Text _ -> true
        | `Pform (Pform.Var (Target | Targets | Workspace_root | Project_root)) -> true
        | `Pform (Pform.Var (Context_name | Profile)) -> true
        | `Pform (Pform.Var (User_var name)) ->
          Bindings.mem (Lazy.force env.bindings) name
        | `Pform (Pform.Var Deps) -> Bindings.all (Lazy.force env.bindings)
        | `Pform (Pform.Macro { macro = Dep; _ }) -> true
        | `Pform (Pform.Macro { macro = Env; _ }) -> not env.local_env
        | `Pform _ -> false)
    ;;

    let copy_input kind ~expand ~as_path src dst env acc =
      let track =
        match (kind : Copy_line_directive.kind), String_with_vars.text_only src with
        | Fallback, Some path -> not (String.contains (Filename.basename path) '.')
        | Copy, _ | Fallback, None -> true
      in
      let known_src = known_path env src in
      let known_dst = env.infer || known_path env dst in
      let*! src, acc = expand src env acc in
      let+! dst, acc = target dst env acc in
      let acc =
        if not track
        then acc
        else (
          let src = Action_builder.map src ~f:as_path in
          let copy =
            Copy_line_directive.{ src; dst; kind; known = known_src && known_dst }
          in
          { acc with copies = copy :: acc.copies })
      in
      Action_builder.both src dst, acc
    ;;

    let copy kind = copy_input kind ~expand:dep ~as_path:Path.as_in_build_dir

    let cat_input sw env acc =
      let version = Expander.project env.expander |> Dune_project.dune_version in
      if version >= (3, 10)
      then deps sw env acc
      else map (dep sw) ~f:List.singleton env acc
    ;;

    let redirect_cat =
      (* One argument may expand to many paths. A concatenation is a
         write, but has no single source to forward. *)
      copy_input Fallback ~expand:cat_input ~as_path:(function
        | [ src ] -> Path.as_in_build_dir src
        | _ -> None)
    ;;

    let prog_args_and_deps ~force_host sw env acc =
      let b =
        let dir = Path.build env.dir in
        let loc = loc sw in
        let* prog, args = Expander.expand env sw ~mode:At_least_one in
        let+ prog =
          match prog with
          | Value.Dir p ->
            User_error.raise
              ~loc
              [ Pp.textf
                  "%s is a directory and cannot be used as an executable"
                  (Path.to_string_maybe_quoted p)
              ]
          | Path p -> Action_builder.return (Ok p)
          | (String _ | Jobs _) as value ->
            let s = Value.to_string value ~dir in
            (match Filename.analyze_program_name s with
             | Relative_to_current_dir | Absolute ->
               Action_builder.return (Ok (Path.relative dir s))
             | In_path ->
               let dir = env.dir in
               let where =
                 if Dune_project.dune_version (Expander.project env.expander) >= (3, 14)
                 then Artifacts.Original_path
                 else Install_dir
               in
               Action_builder.of_memo
               @@
               let open Memo.O in
               let* artifacts = Expander.artifacts env.expander in
               let hint =
                 match s with
                 | "refmt" -> Some "opam install reason"
                 | "rescript_syntax" -> Some "opam install rescript-syntax"
                 | _ -> None
               in
               Artifacts.binary ?hint ~loc:(Some loc) ~where ~dir artifacts s)
        in
        let args = Value.L.to_strings ~dir args in
        match prog with
        | Ok prog ->
          let dep, prog, args = Expander.map_exe ~force_host env.expander prog args in
          Ok prog, args, [ dep ]
        | Error _ as v -> v, args, []
      in
      register_deps b env acc ~f:(function _, _, deps -> deps)
    ;;

    let prog_and_args ~force_host sw env acc =
      Memo.map
        ~f:(fun (x, v) ->
          ( Action_builder.bind
              ~f:(fun (prog, args, _) -> Action_builder.return (prog, args))
              x
          , v ))
        (prog_args_and_deps ~force_host sw env acc)
    ;;
  end
end

type format_generated_diffs =
  | Do_not_format
  | Format of Super_context.t

let rec expand_action ~format_generated_diffs (t : Dune_lang.Action.t)
  : Action.Full.t Action_expander.t
  =
  let module A = Action_expander in
  let module E = Action_expander.E in
  let open Action_expander.O in
  let module O (* [O] for "outcome" *) = Action in
  let expand = expand_action ~format_generated_diffs in
  let expand_run ~force_host prog args =
    let+ args = A.all (List.map args ~f:E.strings)
    and+ prog, more_args = E.prog_and_args ~force_host prog in
    let args = List.concat args in
    prog, more_args @ args
  in
  let expand_run_action ~force_host ~action_name args =
    let string_args =
      List.filter_map args ~f:(function
        | Slang.Literal sw -> Some sw
        | _ -> None)
    in
    if List.length string_args < List.length args
    then
      User_error.raise
        [ Pp.textf "All arguments to \"%s\" action must be strings" action_name ];
    match string_args with
    | prog :: args ->
      let+ prog, args = expand_run ~force_host prog args in
      O.Run { prog; args = Appendable_list.of_list args; can_run_in_action_runner = true }
      |> Action.Full.make
    | [] ->
      User_error.raise
        [ Pp.textf "\"%s\" action must have at least one argument" action_name ]
  in
  match t with
  | Run args -> expand_run_action ~force_host:false ~action_name:"run" args
  | Runexec args -> expand_run_action ~force_host:true ~action_name:"runexec" args
  | With_accepted_exit_codes (pred, t) ->
    let+ t = expand t in
    Action.Full.map t ~f:(fun t -> O.With_accepted_exit_codes (pred, t))
  | Dynamic_run (prog, args) ->
    let+ prog, args = expand_run ~force_host:false prog args in
    Action_plugin.action ~prog ~args |> Action.Full.make
  | Chdir (fn, t) ->
    E.At_rule_eval_stage.path fn ~f:(fun dir ->
      let dir =
        Expander0.as_in_build_dir dir ~loc:(String_with_vars.loc fn) ~what:"Directory"
      in
      A.chdir
        dir
        (let+ t = expand t in
         Action.Full.map t ~f:(O.chdir dir)))
  | Setenv (var, value, t) ->
    E.At_rule_eval_stage.string var ~f:(fun var ->
      let var = Env.Var.of_string var in
      A.set_env
        ~var
        ~value:(E.string value)
        (let+ t = expand t in
         fun ~value -> Action.Full.map t ~f:(fun t -> O.Setenv (var, value, t))))
  | Redirect_out (((Stdout | Outputs) as outputs), dst, perm, Cat [ src ]) ->
    let+ paths, dst = E.redirect_cat src dst in
    Action.Full.make (O.Redirect_out (outputs, dst, perm, O.Cat paths))
  | Redirect_out (outputs, fn, perm, t) ->
    let+ fn = E.target fn
    and+ t = expand t in
    Action.Full.map t ~f:(fun t -> O.Redirect_out (outputs, fn, perm, t))
  | Redirect_in (inputs, fn, t) ->
    let+ fn = E.dep fn
    and+ t = expand t in
    Action.Full.map t ~f:(fun t -> O.Redirect_in (inputs, fn, t))
  | Ignore (outputs, t) ->
    let+ t = expand t in
    Action.Full.map t ~f:(fun t -> O.Ignore (outputs, t))
  | Progn l ->
    let+ l = A.all (List.map l ~f:expand) in
    Action.Full.progn l
  | Concurrent l ->
    let+ l = A.all (List.map l ~f:expand) in
    Action.Full.concurrent l
  | Echo xs ->
    let+ l = A.all (List.map xs ~f:E.strings) in
    let l = List.concat l in
    O.Echo l |> Action.Full.make
  | Cat xs ->
    let+ xs = A.all (List.map xs ~f:E.cat_input) in
    O.Cat (List.concat xs) |> Action.Full.make
  | Copy (x, y) ->
    let+ x, y = E.copy Fallback x y in
    O.Copy (x, y) |> Action.Full.make
  | Symlink (x, y) ->
    let+ x = E.dep x
    and+ y = E.target y in
    O.Symlink (x, y) |> Action.Full.make
  | Copy_and_add_line_directive (x, y) ->
    A.with_expander (fun expander ->
      Expander.context expander
      |> Context.DB.get
      |> Memo.map ~f:(fun context ->
        let+ src, dst = E.copy Copy x y in
        Copy_line_directive.action context ~src ~dst))
  | System x ->
    let+ x = E.string x in
    O.System x |> Action.Full.make
  | Bash x ->
    let+ script = E.string x in
    O.Bash { script; can_run_in_action_runner = true } |> Action.Full.make
  | Write_file (fn, perm, s) ->
    let+ fn = E.target fn
    and+ s = E.string s in
    O.Write_file (fn, perm, s) |> Action.Full.make
  | Mkdir x ->
    (* This code path should in theory be unreachable too, but we don't delete
       it to remember about the check in in case we expose [mkdir] in the syntax
       one day. *)
    let+ path = E.path x in
    (match Path.as_in_build_dir path with
     | Some path -> O.Mkdir path |> Action.Full.make
     | None ->
       User_error.raise
         ~loc:(String_with_vars.loc x)
         [ Pp.text "(mkdir ...) is not supported for paths outside of the workspace:"
         ; Pp.seq
             (Pp.verbatim "  ")
             (Dune_lang.pp
                (List
                   [ Dune_sexp.atom "mkdir"
                   ; Dune_sexp.atom_or_quoted_string (Path.to_string path)
                   ]))
         ])
  | Diff { optional; file1; file2; mode; directory_diffs } ->
    (let+ file1 = E.dep_if_exists file1
     and+ () = E.source_tree_if_directory file1
     and+ file2 =
       if optional
       then E.consume_file file2
       else
         let+ p = E.dep file2 in
         Expander0.as_in_build_dir p ~loc:(String_with_vars.loc file2) ~what:"File"
     in
     file1, file2)
    |> A.bind_action_builder ~f:(fun (file1, file2) ->
      let diff = Action.diff ~optional ~mode ~directory_diffs file1 file2 in
      match format_generated_diffs, optional, mode with
      | Format sctx, true, Text ->
        (match
           let open Option.O in
           let* source = Path.as_in_build_dir file1 in
           let+ source_dir = Path.Build.parent source in
           source_dir, source
         with
         | Some (source_dir, source) ->
           Format_generated.format_diff sctx ~dir:source_dir ~source ~target:file2 ~diff
         | None -> Action_builder.return (Action.Full.make diff))
      | (Do_not_format | Format _), _, _ -> Action_builder.return (Action.Full.make diff))
  | No_infer t -> A.no_infer (expand t)
  | Pipe (outputs, l) ->
    let+ l = A.all (List.map l ~f:expand) in
    Action.Full.pipe outputs l
  | Cram script ->
    let+ script = E.dep script in
    Cram_exec.action script |> Action.Full.make
  | Format_dune_file (src, dst) ->
    A.with_expander (fun expander ->
      let version = Expander.project expander |> Dune_project.dune_version in
      let open Action_expander.O in
      Memo.return
        (let+ src = E.dep src
         and+ dst = E.target dst in
         Format_dune_file.action ~version src dst |> Action.Full.make))
  | Withenv _ | Substitute _ | Patch _ | When _ ->
    (* these can only be provided by the package language which isn't expanded here *)
    assert false
;;

let finish_action action ~chdir ~sandbox ~env =
  let open Action_builder.O in
  let+ sandbox
  and+ env
  and+ action in
  Action.Full.map action ~f:(Action.chdir chdir)
  |> Action.Full.add_sandbox sandbox
  |> Action.Full.add_env env
;;

let expand_targetless
      format_generated_diffs
      t
      sandbox
      ~loc
      ~chdir
      ~deps:deps_written_by_user
      ~expander
      ~what
  =
  let open Action_builder.O in
  let env, expander, sandbox =
    Dep_conf_eval.named ~expander sandbox deps_written_by_user
  in
  let expander =
    Expander.set_expanding_what expander (User_action_without_targets { what })
  in
  let* { Action_builder.With_targets.build = action; targets }, _ =
    expand_action ~format_generated_diffs t
    |> Action_expander.run ~chdir ~targets_dir:None ~expander ~deps:deps_written_by_user
    |> Action_builder.of_memo
  in
  if not (Targets.is_empty targets)
  then
    User_error.raise
      ~loc
      [ Pp.textf
          "%s must not have targets, however I inferred that these files will be created \
           by this action:"
          (String.capitalize what)
      ; pp_targets targets
      ];
  finish_action action ~chdir ~sandbox ~env
;;

let expand_no_targets = expand_targetless Do_not_format
let expand_no_targets_with_formatted_diffs ctx = expand_targetless (Format ctx)

let expand_internal
      format_generated_diffs
      t
      sandbox
      ~loc
      ~chdir
      ~deps:deps_written_by_user
      ~targets_dir
      ~targets:targets_written_by_user
      ~expander
  =
  let env, expander, sandbox =
    Dep_conf_eval.named sandbox ~expander deps_written_by_user
  in
  let expander =
    let expander =
      match (targets_written_by_user : _ Targets_spec.t) with
      | Infer -> expander
      | Static { targets; multiplicity } ->
        Expander.add_bindings_full
          expander
          ~bindings:
            (Pform.Map.singleton
               (Var
                  (match multiplicity with
                   | One -> Target
                   | Multiple -> Targets))
               (Expander.Deps.Without
                  (Memo.return
                     (Value.L.paths
                        (List.map targets ~f:(fun (target, (_ : Targets_spec.Kind.t)) ->
                           Path.build target))))))
    in
    Expander.set_expanding_what expander (User_action targets_written_by_user)
  in
  let+! { Action_builder.With_targets.build = action; targets }, copies =
    expand_action ~format_generated_diffs t
    |> Action_expander.run
         ~chdir
         ~targets_dir:(Some targets_dir)
         ~expander
         ~deps:deps_written_by_user
  in
  let targets =
    match (targets_written_by_user : _ Targets_spec.t) with
    | Infer -> targets
    | Static { targets = targets_written_by_user; multiplicity = _ } ->
      let files, dirs =
        List.partition_map targets_written_by_user ~f:(fun (path, kind) ->
          validate_target_dir ~targets_dir ~loc targets path;
          match kind with
          | File -> Left path
          | Directory -> Right path)
      in
      let files = Path.Build.Set.of_list files in
      let dirs = Path.Build.Set.of_list dirs in
      Targets.combine targets (Targets.create ~files ~dirs)
  in
  let build = finish_action action ~chdir ~sandbox ~env in
  Action_builder.with_targets ~targets build, copies
;;

let expand = expand_internal Do_not_format
let expand_with_formatted_diffs sctx = expand_internal (Format sctx)

(* We re-export [Dune_lang.Action] in the end to avoid polluting the inferred
   types in this module with all the various t's *)
include Dune_lang.Action
