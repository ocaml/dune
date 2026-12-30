Rule plugins can query Dune for build metadata and source files, combining
queries into a single RPC request.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ mkdir -p plugin dir_a dir_b/nested
  $ cat > plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix))
  > (plugin
  >  (name inspect)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > open Lwt.Syntax
  > 
  > let write_rule target contents =
  >   let open Sexp in
  >   [ list
  >       [ atom "rule"
  >       ; list [ atom "target"; atom target ]
  >       ; list
  >           [ atom "action"
  >           ; list [ atom "write-file"; atom target; quoted (contents ^ "\n") ]
  >           ]
  >       ]
  >   ]
  > ;;
  > 
  > let load_rules req =
  >   match Request.decode Sexp.Decoder.string req with
  >   | "combined" ->
  >     let q =
  >       let open Query.O in
  >       let+ prof = Query.profile
  >       and+ safe_string = Query.ocaml_config "safe_string"
  >       and+ prof2 = Query.profile in
  >       Printf.sprintf
  >         "dir=%s profile=%s profile2=%s safe_string=%s"
  >         (Path.to_string (Request.dir req))
  >         prof
  >         prof2
  >         (Option.value safe_string ~default:"<none>")
  >     in
  >     let+ info = Request.query req q in
  >     write_rule "info" info
  >   | "pure" ->
  >     let+ value = Request.query req (Query.return "no-rpc") in
  >     write_rule "pure" value
  >   | "sequential" ->
  >     let* prof = Request.query req Query.profile in
  >     let+ has_dune =
  >       Request.query req (Query.file_exists (Path.relative_exn (Request.dir req) "dune"))
  >     in
  >     write_rule "seq" (Printf.sprintf "%s:%b" prof has_dune)
  >   | "all" ->
  >     let+ items =
  >       Request.query
  >         req
  >         (Query.all
  >            [ Query.profile
  >            ; Query.map
  >                (Query.file_exists (Path.relative_exn (Request.dir req) "dune"))
  >                ~f:string_of_bool
  >            ])
  >     in
  >     write_rule "all" (String.concat "," items)
  >   | "parallel" ->
  >     let+ prof, has_dune =
  >       Lwt.both
  >         (Request.query req Query.profile)
  >         (Request.query
  >            req
  >            (Query.file_exists (Path.relative_exn (Request.dir req) "dune")))
  >     in
  >     write_rule "par" (Printf.sprintf "%s:%b" prof has_dune)
  >   | "paths" ->
  >     let dir = Request.dir req in
  >     let parent = Option.get (Path.parent dir) in
  >     let a_fn = Path.Filename.of_string_exn "a.txt" in
  >     let a_path = Path.relative_filename dir a_fn in
  >     let sub_dir = Path.relative_filename dir (Path.Filename.of_string_exn "sub") in
  >     let other_dir = Path.relative_exn dir "../dir_b/nested" in
  >     let lines =
  >       [ "dir=" ^ Path.to_string dir
  >       ; "parent_is_root=" ^ string_of_bool (Path.is_root parent)
  >       ; "root=" ^ Path.to_string Path.root
  >       ; "basename="
  >         ^ Option.fold ~none:"<root>" ~some:Path.Filename.to_string (Path.basename dir)
  >       ; "a_to_string=" ^ Path.to_string a_path
  >       ; "reach_same=" ^ Path.reach a_path ~from:dir
  >       ; "reach_from_sub=" ^ Path.reach a_path ~from:sub_dir
  >       ; "reach_from_other=" ^ Path.reach a_path ~from:other_dir
  >       ; "reach_from_root=" ^ Path.reach a_path ~from:Path.root
  >       ; "stem=" ^ Path.Filename.to_string (Path.Filename.remove_extension a_fn)
  >       ; "is_txt=" ^ string_of_bool (Path.Filename.check_suffix a_fn ".txt")
  >       ; "drop_txt=" ^ Option.value (Path.Filename.drop_suffix a_fn ~suffix:".txt") ~default:"<none>"
  >       ; "drop_ml=" ^ Option.value (Path.Filename.drop_suffix a_fn ~suffix:".ml") ~default:"<none>"
  >       ; "escape_none=" ^ string_of_bool (Option.is_none (Path.relative dir "../../outside"))
  >       ; "abs_none=" ^ string_of_bool (Option.is_none (Path.relative dir "/etc/hosts"))
  >       ; "bad_fn_slash=" ^ string_of_bool (Option.is_none (Path.Filename.of_string "a/b"))
  >       ; "bad_fn_dotdot=" ^ string_of_bool (Option.is_none (Path.Filename.of_string ".."))
  >       ]
  >     in
  >     Lwt.return (write_rule "paths" (String.concat "\n" lines))
  >   | "source" ->
  >     let dir = Request.dir req in
  >     let* dir_opt = Request.query req (Query.read_dir dir) in
  >     let files, sub_dirs =
  >       match dir_opt with
  >       | None -> [], []
  >       | Some { Query.Dir_contents.files; sub_dirs } -> files, sub_dirs
  >     in
  >     let data_files =
  >       List.filter (fun f -> Path.Filename.check_suffix f ".txt") files
  >     in
  >     let child s = Path.relative_filename dir (Path.Filename.of_string_exn s) in
  >     let parent = Option.get (Path.parent dir) in
  >     let q =
  >       let open Query.O in
  >       let+ contents =
  >         Query.all
  >           (List.map
  >              (fun f ->
  >                let+ c = Query.file_contents (Path.relative_filename dir f) in
  >                f, Option.value c ~default:"<missing>")
  >              data_files)
  >       and+ has_a = Query.file_exists (child "a.txt")
  >       and+ has_missing = Query.file_exists (child "missing.txt")
  >       and+ file_as_dir = Query.dir_exists (child "a.txt")
  >       and+ dir_as_file = Query.file_exists (child "sub")
  >       and+ has_sub = Query.dir_exists (child "sub")
  >       and+ has_ignored = Query.dir_exists (child "ignored")
  >       and+ ignored_dir = Query.read_dir (child "ignored")
  >       and+ missing_contents = Query.file_contents (child "missing.txt")
  >       and+ dir_contents = Query.file_contents (child "sub")
  >       and+ parent_dir = Query.read_dir parent in
  >       let parent_sub_dirs =
  >         match parent_dir with
  >         | None -> []
  >         | Some { Query.Dir_contents.sub_dirs; _ } -> sub_dirs
  >       in
  >       let build_fn = Path.Filename.of_string_exn "_build" in
  >       let lines =
  >         [ "files=" ^ String.concat "," (List.map Path.Filename.to_string files)
  >         ; "sub_dirs=" ^ String.concat "," (List.map Path.Filename.to_string sub_dirs)
  >         ; Printf.sprintf
  >             "exists a=%b missing=%b file_as_dir=%b dir_as_file=%b sub=%b ignored=%b"
  >             has_a
  >             has_missing
  >             file_as_dir
  >             dir_as_file
  >             has_sub
  >             has_ignored
  >         ; "ignored_dir=" ^ if Option.is_some ignored_dir then "some" else "none"
  >         ; "missing_contents=" ^ if Option.is_some missing_contents then "some" else "none"
  >         ; "dir_contents=" ^ if Option.is_some dir_contents then "some" else "none"
  >         ; "parent_has_build="
  >           ^ string_of_bool (List.exists (Path.Filename.equal build_fn) parent_sub_dirs)
  >         ]
  >         @ List.map
  >             (fun (f, c) ->
  >               Printf.sprintf "%s=%s" (Path.Filename.to_string f) (String.trim c))
  >             contents
  >       in
  >       String.concat "\n" lines
  >     in
  >     let+ report = Request.query req q in
  >     write_rule "report" report
  >   | "build-path" ->
  >     let build_dir = Path.relative_exn Path.root "_build" in
  >     let* _ = Request.query req (Query.dir_exists build_dir) in
  >     Lwt.return []
  >   | "toolchain" ->
  >     let dune_project = Path.relative_exn (Request.project_root req) "dune-project" in
  >     let q =
  >       let open Query.O in
  >       let+ has_dune_project = Query.file_exists dune_project
  >       and+ version = Query.ocaml_config "version"
  >       and+ safe_string = Query.ocaml_config "safe_string"
  >       and+ unknown = Query.ocaml_config "no_such_ocaml_config_key" in
  >       String.concat
  >         "\n"
  >         [ "project_root=" ^ Path.to_string (Request.project_root req)
  >         ; "has_dune_project=" ^ string_of_bool has_dune_project
  >         ; "has_version=" ^ string_of_bool (Option.is_some version)
  >         ; "safe_string=" ^ Option.value safe_string ~default:"<none>"
  >         ; "unknown=" ^ Option.value unknown ~default:"<none>"
  >         ]
  >     in
  >     let+ report = Request.query req q in
  >     write_rule "toolchain" report
  >   | other -> error ~loc:(Request.loc req) ("unknown mode: " ^ other)
  > ;;
  > 
  > let () = Lwt_main.run (run load_rules)
  > EOF

Combined queries (including duplicates) batch into a single RPC request.

  $ query_count () {
  >   trace_jq '
  >     [ .[]
  >     | select(.cat == "rpc" and .name == "request"
  >              and .args.meth == "dune/rules-plugin/query"
  >              and .args.stage == "start")
  >     ] | length'
  > }
  $ echo '(plugin.inspect combined)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/info
  $ cat _build/default/dir_a/info
  dir=dir_a profile=dev profile2=dev safe_string=true
  $ query_count
  1

Query.all also batches into a single RPC request.

  $ echo '(plugin.inspect all)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/all
  $ cat _build/default/dir_a/all
  dev,true
  $ query_count
  1

Pure queries (Query.return) perform zero RPC round-trips.

  $ echo '(plugin.inspect pure)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/pure
  $ cat _build/default/dir_a/pure
  no-rpc
  $ query_count
  0

Multiple sequential or concurrent Request.query calls work in the same
invocation.

  $ echo '(plugin.inspect sequential)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/seq
  $ cat _build/default/dir_a/seq
  dev:true
  $ query_count
  2
  $ echo '(plugin.inspect parallel)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/par
  $ cat _build/default/dir_a/par
  dev:true
  $ query_count
  2

Queries reflect the active build profile and work concurrently across
directories.

  $ echo '(plugin.inspect combined)' > dir_a/dune
  $ echo '(plugin.inspect combined)' > dir_b/nested/dune
  $ dune build --profile release dir_a/info dir_b/nested/info
  $ cat _build/default/dir_a/info
  dir=dir_a profile=release profile2=release safe_string=true
  $ cat _build/default/dir_b/nested/info
  dir=dir_b/nested profile=release profile2=release safe_string=true

Custom profile names are returned verbatim.

  $ dune build --profile custom dir_a/info
  $ cat _build/default/dir_a/info
  dir=dir_a profile=custom profile2=custom safe_string=true

Cross-context builds report the target context's profile rather than the host
context's profile.

  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (context
  >  (default
  >   (profile dev)))
  > (context
  >  (default
  >   (name cross)
  >   (host default)
  >   (profile release)))
  > EOF
  $ dune build _build/cross/dir_a/info
  $ cat _build/cross/dir_a/info
  dir=dir_a profile=release profile2=release safe_string=true

`Request.dir`, `Path`, and `Path.Filename` manipulate normalized source paths
and basenames without issuing an RPC query.

  $ rm -f dune-workspace
  $ echo '(plugin.inspect paths)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/paths
  $ cat _build/default/dir_a/paths
  dir=dir_a
  parent_is_root=true
  root=.
  basename=dir_a
  a_to_string=dir_a/a.txt
  reach_same=a.txt
  reach_from_sub=../a.txt
  reach_from_other=../../dir_a/a.txt
  reach_from_root=dir_a/a.txt
  stem=a
  is_txt=true
  drop_txt=a
  drop_ml=<none>
  escape_none=true
  abs_none=true
  bad_fn_slash=true
  bad_fn_dotdot=true
  $ query_count
  0

Source file and directory queries inspect tracked source files, respect
`(dirs ...)` exclusions, hide `_build`, and batch into a single RPC request.

  $ mkdir -p src_dir/sub src_dir/ignored
  $ printf 'hello\n' > src_dir/a.txt
  $ printf 'world\n' > src_dir/b.txt
  $ printf 'secret\n' > src_dir/ignored/c.txt
  $ cat > src_dir/dune <<'EOF'
  > (dirs :standard \ ignored)
  > (plugin.inspect source)
  > EOF
  $ DUNE_TRACE=rpc dune build src_dir/report
  $ cat _build/default/src_dir/report
  files=a.txt,b.txt,dune
  sub_dirs=sub
  exists a=true missing=false file_as_dir=false dir_as_file=false sub=true ignored=false
  ignored_dir=none
  missing_contents=none
  dir_contents=none
  parent_has_build=false
  a.txt=hello
  b.txt=world
  $ query_count
  2

Modifying or adding queried source files triggers rule regeneration.

  $ printf 'updated\n' > src_dir/a.txt
  $ printf 'extra\n' > src_dir/c.txt
  $ dune build src_dir/report
  $ cat _build/default/src_dir/report
  files=a.txt,b.txt,c.txt,dune
  sub_dirs=sub
  exists a=true missing=false file_as_dir=false dir_as_file=false sub=true ignored=false
  ignored_dir=none
  missing_contents=none
  dir_contents=none
  parent_has_build=false
  a.txt=updated
  b.txt=world
  c.txt=extra

Paths inside `_build` are rejected cleanly by Dune.

  $ echo '(plugin.inspect build-path)' > dir_a/dune
  $ dune build dir_a/info
  File "dir_a/dune", line 1, characters 0-27:
  1 | (plugin.inspect build-path)
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Rule plugin "inspect" failed:
  Invalid_argument("Dune_rules_plugin.Request.query: source path \"_build\" is in the build directory")
  [1]

Project root and OCaml configuration can be queried together in a single RPC
request.

  $ echo '(plugin.inspect toolchain)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/toolchain
  $ cat _build/default/dir_a/toolchain
  project_root=.
  has_dune_project=true
  has_version=true
  safe_string=true
  unknown=<none>
  $ query_count
  1

In a nested subproject, `Request.project_root` returns that subproject's root.

  $ mkdir -p subproj/plugin subproj/nested
  $ cat > subproj/dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ cat > subproj/plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix))
  > (plugin
  >  (name sub_inspect)
  >  (executable ./rules.exe))
  > EOF
  $ cp plugin/rules.ml subproj/plugin/rules.ml
  $ echo '(plugin.sub_inspect toolchain)' > subproj/nested/dune
  $ dune build subproj/nested/toolchain
  $ head -n 2 _build/default/subproj/nested/toolchain
  project_root=subproj
  has_dune_project=true
