Rule plugins can query Dune for invocation metadata such as the directory and
build profile, combining queries into a single RPC request.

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
  >       let+ dir = Query.directory
  >       and+ prof = Query.profile
  >       and+ dir2 = Query.directory in
  >       Printf.sprintf
  >         "dir=%s dir2=%s req_dir=%s profile=%s"
  >         (Path.to_string dir)
  >         (Path.to_string dir2)
  >         (Path.to_string (Request.dir req))
  >         prof
  >     in
  >     let+ info = Request.query req q in
  >     write_rule "info" info
  >   | "pure" ->
  >     let+ value = Request.query req (Query.return "no-rpc") in
  >     write_rule "pure" value
  >   | "sequential" ->
  >     let* dir = Request.query req Query.directory in
  >     let+ prof = Request.query req Query.profile in
  >     write_rule "seq" (Printf.sprintf "%s:%s" (Path.to_string dir) prof)
  >   | "all" ->
  >     let+ items =
  >       Request.query
  >         req
  >         (Query.all [ Query.map Query.directory ~f:Path.to_string; Query.profile ])
  >     in
  >     write_rule "all" (String.concat "," items)
  >   | "parallel" ->
  >     let+ dir, prof =
  >       Lwt.both (Request.query req Query.directory) (Request.query req Query.profile)
  >     in
  >     write_rule "par" (Printf.sprintf "%s:%s" (Path.to_string dir) prof)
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
  >       ; "escape_none=" ^ string_of_bool (Option.is_none (Path.relative dir "../../outside"))
  >       ; "abs_none=" ^ string_of_bool (Option.is_none (Path.relative dir "/etc/hosts"))
  >       ; "bad_fn_slash=" ^ string_of_bool (Option.is_none (Path.Filename.of_string "a/b"))
  >       ; "bad_fn_dotdot=" ^ string_of_bool (Option.is_none (Path.Filename.of_string ".."))
  >       ]
  >     in
  >     Lwt.return (write_rule "paths" (String.concat "\n" lines))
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
  dir=dir_a dir2=dir_a req_dir=dir_a profile=dev
  $ query_count
  1

Query.all also batches into a single RPC request.

  $ echo '(plugin.inspect all)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/all
  $ cat _build/default/dir_a/all
  dir_a,dev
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
  dir_a:dev
  $ query_count
  2
  $ echo '(plugin.inspect parallel)' > dir_a/dune
  $ DUNE_TRACE=rpc dune build dir_a/par
  $ cat _build/default/dir_a/par
  dir_a:dev
  $ query_count
  2

Queries reflect the active build profile and work concurrently across
directories.

  $ echo '(plugin.inspect combined)' > dir_a/dune
  $ echo '(plugin.inspect combined)' > dir_b/nested/dune
  $ dune build --profile release dir_a/info dir_b/nested/info
  $ cat _build/default/dir_a/info
  dir=dir_a dir2=dir_a req_dir=dir_a profile=release
  $ cat _build/default/dir_b/nested/info
  dir=dir_b/nested dir2=dir_b/nested req_dir=dir_b/nested profile=release

Custom profile names are returned verbatim.

  $ dune build --profile custom dir_a/info
  $ cat _build/default/dir_a/info
  dir=dir_a dir2=dir_a req_dir=dir_a profile=custom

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
  dir=dir_a dir2=dir_a req_dir=dir_a profile=release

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
  escape_none=true
  abs_none=true
  bad_fn_slash=true
  bad_fn_dotdot=true
  $ query_count
  0
