open Import

type t =
  { local_binaries : File_binding.Expanded.t list Memo.Lazy.t
  ; base_env : Env.t Memo.Lazy.t
  ; local_bin_dirs : Path.t list Memo.Lazy.t
  ; external_env : Env.t Memo.Lazy.t
  ; context_env : Env.t Memo.Lazy.t
  ; artifacts : Artifacts.t Memo.Lazy.t
  }

let local_binaries t = Memo.Lazy.force t.local_binaries
let base_env t = Memo.Lazy.force t.base_env
let local_bin_dirs t = Memo.Lazy.force t.local_bin_dirs
let external_env t = Memo.Lazy.force t.external_env
let context_env t = Memo.Lazy.force t.context_env
let artifacts t = Memo.Lazy.force t.artifacts

let expand_str_lazy expander sw =
  Memo.Option.value (String_with_vars.text_only sw) ~default:(fun () ->
    let open Memo.O in
    let* expander = expander in
    Expander.No_deps.expand_str expander sw)
;;

let make
      ~dir
      ~inherit_from
      ~config_stanza
      ~profile
      ~expander
      ~default_env
      ~default_artifacts
      ~visible_packages
      ~lockdir_bin_paths
  =
  let open Memo.O in
  let config = Dune_env.find config_stanza ~profile in
  let inherited ~field ~root extend =
    Memo.lazy_ ~name:"inherited-environment-field" (fun () ->
      (match inherit_from with
       | None -> root
       | Some t -> Memo.Lazy.force t >>= field)
      >>= extend)
  in
  let config_binaries = Option.value config.binaries ~default:[] in
  let local_bin_dirs =
    inherited ~field:local_bin_dirs ~root:(Memo.return []) (fun dirs ->
      (* Setting PATH also replaces what the parents added to it. *)
      let dirs = if Env.mem config.env_vars ~var:Env_path.var then [] else dirs in
      Memo.return
        (match config_binaries with
         | [] -> dirs
         | _ :: _ -> (Artifacts.local_bin dir |> Path.build) :: dirs))
  in
  let base_env =
    inherited ~field:base_env ~root:default_env (fun env ->
      Memo.return (Env.extend_env env config.env_vars))
  in
  let external_env =
    Memo.lazy_ ~name:"external-env" (fun () ->
      let+ env = Memo.Lazy.force base_env
      and+ dirs = Memo.Lazy.force local_bin_dirs in
      Env_path.cons_multi env ~dirs)
  in
  let context_env =
    Memo.lazy_ ~name:"context-env" ~cutoff:Env.equal (fun () ->
      let+ env = Memo.Lazy.force base_env
      and+ dirs = Memo.Lazy.force local_bin_dirs
      and+ lockdir_bin_paths = lockdir_bin_paths in
      Env_path.cons_multi env ~dirs:lockdir_bin_paths |> Env_path.cons_multi ~dirs)
  in
  let artifacts =
    inherited ~field:artifacts ~root:default_artifacts (fun binaries ->
      let* visible_packages = visible_packages in
      Memo.parallel_map
        config_binaries
        ~f:(File_binding_expand.expand ~dir ~f:(expand_str_lazy expander))
      >>| Artifacts.add_binaries binaries ~dir
      >>| Artifacts.set_visible_packages ~visible_packages)
  in
  let local_binaries =
    Memo.lazy_ ~name:"local-binaries" (fun () ->
      let+ binaries = Memo.Lazy.force artifacts >>= Artifacts.local_binaries in
      match config_binaries with
      | [] -> binaries
      | _ :: _ ->
        let dir = Some (Path.Build.drop_build_context_exn dir) in
        List.filter binaries ~f:(fun binding ->
          Option.equal Path.Source.equal dir (File_binding.Expanded.dir binding)))
  in
  { base_env; local_bin_dirs; external_env; context_env; artifacts; local_binaries }
;;
