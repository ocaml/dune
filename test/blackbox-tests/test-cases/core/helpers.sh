is_linked() {
  nlinks=$(dune_cmd stat hardlinks "$1")
  [ "$nlinks" -gt 1 ] && echo linked || echo not linked
}

setup_xdg_runtime_dir () {
    export XDG_RUNTIME_DIR="${TMPDIR:-$PWD}/.xdg-runtime"
    mkdir -p "$XDG_RUNTIME_DIR"
    chmod 700 "$XDG_RUNTIME_DIR"
}

setup_basic_shared_cache_project () {
    local mode="$1"

    cat > config <<EOF
(lang dune 3.0)
(cache enabled)
EOF
    if [ "$mode" != "default" ]; then
        cat >> config <<EOF
(cache-storage-mode $mode)
EOF
    fi
    cat > dune-project <<EOF
(lang dune 3.5)
EOF
    cat > dune <<'EOF'
(rule
 (deps source)
 (targets target1 target2)
 (action
  (progn
   (no-infer (with-stdout-to beacon (echo "")))
   (with-stdout-to target1 (cat source))
   (with-stdout-to target2 (cat source source)))))
EOF
    cat > source <<'EOF'
\_o< COIN
EOF
}

setup_shared_cache_history_project() {
  make_dune_project 2.1 || return
  local version
  for version in v1 v2; do
    cat >"dune-$version" <<-EOF || return
	(rule
	 (targets t1)
	 (action (bash "echo running; echo $version > t1")))
	(rule
	 (deps t1)
	 (targets t2)
	 (action (bash "echo running; cat t1 t1 > t2")))
	EOF
  done
}

# Invoke dune's shell completion protocol for the given subcommand/token and
# print just the candidate values, one per line. The protocol output also
# carries Subcommands/Options groups which we filter out here.
#
# Cmdliner identifies the word under the cursor with a `--__complete=<token>`
# marker at that position (see vendor/cmdliner/src/tool/cmdliner_data.ml); the
# last argument here is treated as that token.
#
# Usage: dune_complete <subcmd> [<arg>...] <token>
dune_complete() {
  local token="${!#}"
  local args=("${@:1:$#-1}")
  dune --__complete "${args[@]}" "--__complete=$token" | awk '
    /^group$/ { getline g; current = g; next }
    current == "Values" && /^item$/ { getline name; print name }
  '
}

make_sandboxed_dune() {
  {
    echo "#!$(command -v bash)"
    echo 'DUNE_SANDBOX=symlink dune "$@"'
  } >sdune
  chmod +x sdune
}

make_mypkg_bin_project() {
  local message="${1:-hello from mybin}"
  cat > dune-project <<- EOF
	(lang dune 3.24)
	(package (name mypkg))
	EOF
  mkdir src
  cat > src/dune <<-'EOF'
	(executable
	 (public_name mybin)
	 (package mypkg)
	 (modes byte))
	EOF
  cat > src/mybin.ml <<- EOF
	let () = print_endline "$message"
	EOF
}

make_mypkg_lib_project() {
  make_dune_project 3.24
  cat >> dune-project <<-'EOF'
	(package (name mypkg))
	EOF
  mkdir src
  cat > src/dune <<-'EOF'
	(library (public_name mypkg))
	EOF
  cat > src/mypkg.ml <<-'EOF'
	let x = 1
	EOF
}

make_mypkg_stubs_project() {
  make_dune_project 3.24
  cat >> dune-project <<-'EOF'
	(package (name mypkg))
	EOF
  mkdir src
  cat > src/dune <<-'EOF'
	(library
	 (public_name mypkg)
	 (foreign_stubs (language c) (names stub)))
	EOF
  cat > src/mypkg.ml <<-'EOF'
	let x = 1
	EOF
  cat > src/stub.c <<-'EOF'
	#include <caml/mlvalues.h>
	CAMLprim value mypkg_stub(value unit) { return Val_unit; }
	EOF
}

write_stublibs_ab_producer() {
  (cd producer && make_dune_project_with_package 3.13 pkg) || return
  local lib
  for lib in a b; do
    cat <<-EOF
	(library
	 (name $lib)
	 (public_name pkg.$lib)
	 (modules $lib)
	 (foreign_stubs (language c) (names ${lib}_stubs)))
	EOF
  done >producer/dune
}

write_stublibs_primitive() {
  local file="$1" primitive="$2" result="$3"
  cat >"$file" <<-EOF
	#include <caml/mlvalues.h>
	CAMLprim value $primitive(value unit) { return Val_int($result); }
	EOF
}

install_stublibs_producer() {
  dune build --root producer @install &&
    dune install --root producer --prefix "$PWD/prefix" 2>/dev/null &&
    export OCAMLPATH="$PWD/prefix/lib"
}

make_install_include_project() {
  make_dune_project 3.5
  cat >> dune-project <<-'EOF'
	(package (name hello))
	EOF
  cat > dune <<-'EOF'
	(executable
	 (public_name hello)
	 (modes byte))
	
	(install
	 (files (include foo.sexp))
	 (section share))
	EOF
  cat > hello.ml <<-'EOF'
	let () = print_endline "Hello, World!"
	EOF
}

write_stdlib_mystdlib_sources() {
  mkdir -p stdlib
  cat > stdlib/other.ml <<-'EOF'
	let other () = Mystdlib.defined_in_stdlib
	EOF
  cat > stdlib/one_module.ml <<-'EOF'
	let foo = "foo"
	EOF
  cat > stdlib/mystdlib.ml <<-'EOF'
	let defined_in_stdlib = "defined"
	module One_module = One_module
	module Other = Other
	EOF
}

make_value_library() {
  local dir="$1"
  local name="$2"
  local value="$3"
  local value_name="${4:-value}"

  mkdir "$dir"
  cat > "$dir/dune" <<- EOF
	(library
	 (name ${name}))
	EOF
  cat > "$dir/${name}.ml" <<- EOF
	let ${value_name} = ${value}
	EOF
  cat > "$dir/${name}.mli" <<- EOF
	val ${value_name} : int
	EOF
}

make_mylib_consumer_executable() {
  cat > dune <<-'EOF'
	(executable
	 (name main)
	 (libraries mylib))
	EOF
  cat > uses_lib.ml <<-'EOF'
	let get_value () = Mylib.value
	EOF
  cat > uses_lib.mli <<-'EOF'
	val get_value : unit -> int
	EOF
  cat > no_use_lib.ml <<-'EOF'
	let compute x = x + 1
	EOF
  cat > no_use_lib.mli <<-'EOF'
	val compute : int -> int
	EOF
  cat > main.ml <<-'EOF'
	let () =
	  print_int (Uses_lib.get_value ());
	  print_int (No_use_lib.compute 5)
	EOF
}

write_original_name_xy() {
  cat > original_name.mli <<-'EOF'
	val x : string
	val y : int
	EOF
  cat > original_name.ml <<-'EOF'
	let x = "hello"
	let y = 42
	EOF
}

write_mylib_with_new_function() {
  cat > lib/mylib.mli <<-'EOF'
	val value : int
	val new_function : unit -> string
	EOF
  cat > lib/mylib.ml <<-'EOF'
	let value = 42
	let new_function () = "hello"
	EOF
}

write_bin_pform_inline_tests_fixture() {
  local deps="${1:?}"

  cat > dump_path.ml <<- EOF
	let () =
	  let oc = open_out "$PWD/path.out" in
	  output_string oc (Sys.getenv "PATH");
	  close_out oc
	EOF
  cat > dune <<- EOF
	(library
	 (name check_backend)
	 (modules ())
	 (inline_tests.backend
	  (generate_runner (cat dump_path.ml))))
	(library
	 (name testlib)
	 (inline_tests
	  (modes byte)
	  (backend check_backend)
	  (deps ${deps})))
	EOF
  : > testlib.ml
}

make_and_enter_private_only_packages_project() {
  local macro="$1"
  local lib1_extra="${2:-}"

  mkdir lib-private-only-packages
  cd lib-private-only-packages || return
  mkdir lib1 lib2
  cat >dune-project <<-'EOF'
	(lang dune 2.8)
	(name lib-private-test)
	(package (name public_lib1))
	(package (name public_lib2))
	EOF
  {
    echo "(library"
    echo " (name lib1)"
    if [ -n "$lib1_extra" ]; then
      echo " ${lib1_extra}"
    fi
    echo " (public_name public_lib1))"
  } > lib1/dune
  touch lib1/lib1.ml
  cat >lib2/dune <<- EOF
	(library
	 (name lib2)
	 (public_name public_lib2))
	(rule
	 (with-stdout-to lib2.ml (echo "let _ = {|%{${macro}:lib1:lib1.ml}|}")))
	EOF
}

make_cross_lib_open_fixture() {
  local prelude_source="$1" type_name="$2" open_flags="$3"

  make_dune_project 3.24
  mkdir prelude middle consumer
  echo '(library (name prelude))' >prelude/dune
  printf 'type %s = Red | Green | Blue\n' "$type_name" \
    >"prelude/$prelude_source"
  cat >middle/dune <<-EOF
	(library
	 (name middle)
	 (libraries prelude)
	 (flags (:standard $open_flags)))
	EOF
  printf 'val pick : unit -> %s\n' "$type_name" >middle/middle.mli
  echo 'let pick () = Green' >middle/middle.ml
  cat >consumer/dune <<-'EOF'
	(executable (name consumer) (libraries middle prelude))
	EOF
  cat >consumer/consumer.ml <<-'EOF'
	let () = match Middle.pick () with
	  | Green -> print_endline "g"
	  | Red | Blue -> print_endline "nb"
	EOF
}

write_simple_inline_tests_backend() {
  cat >dune <<-'EOF'
	(library
	 (name backend_simple)
	 (modules ())
	 (inline_tests.backend
	  (generate_runner (run sed "s/(\\*TEST:\\(.*\\)\\*)/let () = if \"%{inline_tests}\" = \"enabled\" then \\1;;/" %{impl-files}))))
	
	(library
	 (name foo_simple)
	 (inline_tests
	  (modes byte)
	  (backend backend_simple)))
	EOF
}

make_noop_ppx_rewriter() {
  mkdir ppx
  cat > ppx/dune <<-'EOF'
	(library
	 (name ppx_noop)
	 (kind ppx_rewriter)
	 (ppx.driver (main Ppx_noop.main)))
	EOF
  cat > ppx/ppx_noop.ml <<-'EOF'
	let main () =
	  let n = Array.length Sys.argv in
	  if n < 4 || Sys.argv.(1) <> "--as-ppx" then assert false;
	  let input = Sys.argv.(n - 2) in
	  let output = Sys.argv.(n - 1) in
	  Filename.quote_command "cp" [input; output]
	  |> Sys.command
	  |> exit
	EOF
}

make_foreign_header_consumer() {
  make_dune_project 3.8
  cat > dune <<-'EOF'
	(executable
	 (name bar)
	 (foreign_stubs
	  (language c)
	  (include_dirs (lib mypkg))
	  (names foo)))
	EOF
  touch bar.ml
  cat > foo.c
}

make_foreign_stubs_include_dirs_project() {
  cat > dune <<-'EOF'
	(library
	 (name foo)
	 (foreign_stubs
	  (language c)
	  (names bar)
	  (include_dirs (include foo))))
	EOF
}

make_directory_targets_project() {
  local version="${1:-3.23}"
  cat > dune-project <<- EOF
	(lang dune ${version})
	(using directory-targets 0.1)
	EOF
}

make_empty_child_directory_target_project() {
  make_directory_targets_project 3.10
  cat > dune <<-'EOF'
	(rule
	 (target (dir output))
	 (action
	  (progn
	   (run mkdir output)
	   (run mkdir output/child)
	   (run touch output/file))))
	EOF
}

write_directory_target_contents_rules() {
  local deps="$1"

  cat > dune <<- EOF
	(rule
	  (deps ${deps})
	  (targets (dir output))
	  (action (bash "\| echo running;
	                "\| mkdir -p output/subdir;
	                "\| cat src_a > output/new-a;
	                "\| cat src_b > output/subdir/b
	 )))
	(rule
	  (deps output)
	  (target contents)
	  (action (bash "echo running; echo 'new-a:' > contents; cat output/new-a >> contents; echo 'b:' >> contents; cat output/subdir/b >> contents")))
	EOF
}

write_directory_diff_keep_rule() {
  cat > dune <<-'EOF'
	(rule
	 (targets (dir actual))
	 (action (system "mkdir -p actual && printf 'keep\n' > actual/keep")))
	
	(rule
	 (alias runtest)
	 (action (diff expected actual)))
	EOF
}

write_cross_compilation_repro_project() {
  local dir="${1:-.}"
  local modules="${2:-}"

  mkdir -p "$dir"
  cat > "$dir/dune-project" <<-'EOF'
	(lang dune 3.7)
	(package (name repro))
	EOF
  cat > "$dir/dune" <<- EOF
	(executable
	 (name gen)
	 (modules gen)
	 (enabled_if
	  (= %{context_name} "default"))
	 (libraries libdep))
	(rule
	 (with-stdout-to
	  gen.ml
	  (echo "let () = Format.printf \"let x = 1\"")))
	(library
	 (name repro)
	 (public_name repro)
	 (modules${modules:+ ${modules}}))
	EOF
  if [ -n "$modules" ]; then
    cat >> "$dir/dune" <<-'EOF'
	(rule
	 (with-stdout-to
	  foo.ml
	  (run ./gen.exe)))
	EOF
  fi
}

make_dune_cache_copy_project() {
  make_dune_project 2.1
  cat > dune <<-'EOF'
	(rule
	  (deps source)
	  (targets target)
	  (action (copy source target)))
	EOF
  cat > source <<-'EOF'
	\_o< COIN
	EOF
}

make_promotion_test_project() {
  make_dune_project 2.0
  cat > dune <<-'EOF'
	(rule
	 (alias runtest)
	 (action
	  (diff a.expected a.actual)))
	
	(rule
	 (with-stdout-to a.actual
	  (echo "A actual\n")))
	
	(rule
	 (alias runtest)
	 (action
	  (progn
	   (with-stdout-to b.actual
	    (echo "B actual\n"))
	   (diff? b.expected b.actual))))
	EOF
  if [ "${1:-}" = "with-c" ]; then
    cat >> dune <<-'EOF'
	
	(rule
	 (alias runtest)
	 (action
	  (diff? c.expected c.actual)))
	EOF
  fi
}

make_bar_baz_packages_project() {
  cat > dune-project <<-'EOF'
	(lang dune 3.13)
	(package (name bar) (allow_empty))
	(package (name baz) (allow_empty))
	EOF
}

write_duplicate_foo_public_libraries() {
  cat > dune <<-'EOF'
	(library
	 (name foo)
	 (public_name bar.foo))
	(library
	 (name foo)
	 (public_name baz.foo))
	EOF
}

write_target_promotion_rules() {
  local mode="$1"

  cat > dune <<- EOF
	(rule
	 (mode ${mode})
	 (deps original)
	 (target promoted)
	 (action (copy %{deps} %{target})))
	(rule
	 (deps promoted)
	 (target result)
	 (action (system "cat promoted promoted > result")))
	EOF
}

write_site_test_reader() {
  cat > site_reader.ml <<-'EOF'
	let print dirs name =
	  let paths = List.map (fun dir -> Filename.concat dir name) dirs in
	  match List.find_opt Sys.file_exists paths with
	  | None ->
	    Printf.printf "%s: missing\n" name;
	    false
	  | Some path ->
	    let contents = In_channel.with_open_text path input_line in
	    Printf.printf "%s: %s\n" name contents;
	    true
	EOF
}

write_package_site_test_project() {
  unset DUNE_DIR_LOCATIONS
  cat > dune-project <<-'EOF'
	(lang dune 3.1)
	(using dune_site 0.1)
	(package (name foo) (sites (share data)))
	EOF
  cat > dune <<-'EOF'
	(executable (public_name main) (package foo) (libraries dune-site))
	(generate_sites_module (module sites) (sites foo))
	(install (package foo) (section (site (foo data))) (files foo.txt))
	EOF
  write_site_test_reader
  cat > main.ml <<-'EOF'
	let () =
	  let names = List.tl (Array.to_list Sys.argv) in
	  let found = List.map (Site_reader.print Sites.Sites.data) names in
	  if List.mem false found then exit 1
	EOF
  echo foo > foo.txt
}

write_sites_plugin_app_dune() {
  local version="$1"
  local executable_package="${2:-}"

  cat > dune-project <<- EOF
	(lang dune ${version})
	(using dune_site 0.1)
	(name app)
	
	(package
	 (name app)
	 (sites (lib plugins)))
	EOF
  {
    echo "(executable"
    echo " (public_name app)"
    echo " (modes byte)"
    if [ -n "$executable_package" ]; then
      echo " ${executable_package}"
    fi
    cat <<-'EOF'
	 (modules sites app)
	 (libraries app.register dune-site dune-site.plugins))
	
	(library
	 (public_name app.register)
	 (modes byte)
	 (name registration)
	 (modules registration))
	
	(generate_sites_module
	 (module sites)
	 (plugins (app plugins)))
	EOF
  } > dune
}

write_sites_plugin_app_sources() {
  cat > registration.ml <<-'EOF'
	let todo : (unit -> unit) Queue.t = Queue.create ()
	EOF
  cat > app.ml <<-'EOF'
	(* load all the available plugins *)
	let () = Sites.Plugins.Plugins.load_all ()
	
	let () = print_endline "Main app starts..."
	(* Execute the code registered by the plugins *)
	let () = Queue.iter (fun f -> f ()) Registration.todo
	EOF
}

write_sites_plugin_impl() {
  cat > plugin/plugin1_impl.ml <<-'EOF'
	let () =
	print_endline "Registration of Plugin1";
	Queue.add (fun () -> print_endline "Plugin1 is doing something...") Registration.todo
	EOF
}

write_sites_plugin_dune() {
  cat > plugin/dune <<-'EOF'
	(library
	 (public_name plugin1.plugin1_impl)
	 (name plugin1_impl)
	 (modules plugin1_impl)
	 (libraries app.register))
	
	(plugin
	 (name plugin1)
	 (libraries plugin1.plugin1_impl)
	 (site (app plugins)))
	EOF
}

make_toplevel_plugin_host() {
  local loader="${1:-}"

  cat > dune-project <<-'EOF'
	(lang dune 3.7)
	(using dune_site 0.1)
	(name top_with_plugins)
	(wrapped_executables false)
	(map_workspace_root false)
	
	(package
	 (name top_with_plugins)
	 (sites (lib top_plugins)))
	EOF

  cat > dune <<-'EOF'
	(executable
	 (public_name top_with_plugins)
	 (name top_with_plugins)
	 (modes byte)
	 (flags :standard -safe-string)
	 (modules sites top_with_plugins)
	 (link_flags (-linkall))
	 (libraries compiler-libs.toplevel
	  top_with_plugins.register dune-site dune-site.plugins
	EOF
  if [ -n "$loader" ]; then
    printf '\t  %s\n' "$loader" >> dune
  fi
  cat >> dune <<-'EOF'
	))
	
	(library
	 (public_name top_with_plugins.register)
	 (modes byte)
	 (name registration)
	 (modules registration))
	
	(generate_sites_module
	 (module sites)
	 (plugins (top_with_plugins top_plugins)))
	EOF
}

write_toplevel_plugin_sources() {
  cat > top_with_plugins.ml <<-'EOF'
	let main () =
	  print_endline "\nMain app really starts...";
	  (* load all the available plugins *)
	  Sites.Plugins.Top_plugins.load_all ();
	  print_endline "Main app after loading plugins...";
	  (* Execute the code registered by the plugins *)
	  print_endline "Main app executing registered plugins...";
	  Queue.iter (fun f -> f ()) Registration.todo;
	  print_endline "Main app after executing registered plugins...";
	  exit (Topmain.main ())
	
	let () =
	    main()
	EOF

  cat > registration.ml <<-'EOF'
	let todo : (unit -> unit) Queue.t = Queue.create ()
	let register f =
	  print_endline "In register";
	  Queue.add f todo;
	  print_endline "Done in register";
	EOF
}

make_toplevel_plugin() {
  local n="$1"
  local dir="plugin${n}"
  local impl="plugin${n}_impl"

  mkdir "$dir"
  cat > "$dir/dune-project" <<- EOF
	(lang dune 3.7)
	(using dune_site 0.1)
	
	(generate_opam_files true)
	(wrapped_executables false)
	(map_workspace_root false)
	(package
	 (name top-plugin${n}))
	EOF

  cat > "$dir/dune" <<- EOF
	(library
	 (public_name top-plugin${n}.${impl})
	 (modes byte)
	 (name ${impl})
	 (modules ${impl})
	 (libraries top_with_plugins.register))
	
	(plugin
	 (name plugin${n})
	 (libraries top-plugin${n}.${impl})
	 (site (top_with_plugins top_plugins)))
	EOF

  cat > "$dir/${impl}.ml" <<- EOF
	let myfun () =
	  print_endline "Plugin${n} is doing something..."
	
	let () =
	  print_endline "Registration of Plugin${n}";
	  Registration.register myfun;
	  print_endline "Done with registration of Plugin${n}";
	EOF
}

make_simple_rpc_watch_project() {
  make_dune_project 3.23
  cat > dune <<-'EOF'
	(rule
	 (target x)
	 (action (write-file %{target} ok)))
	EOF
}

wait_for_success_with_timeout () {
    wait_for_line_with_timeout "$1" Success "$2"
}

# Wait until the watch server has written at least COUNT build summaries
# ("..., waiting for filesystem changes...") to .#dune-output. The summary is
# emitted after build-finish trace events, subreaper cleanup, and returning the
# build loop to idle.
wait_for_watch_build_summary () {
    wait_for_line_count_with_timeout \
        .#dune-output '.*, waiting for filesystem changes\.\.\.' "$1" 500
}

# Wait until the latest build-start/build-finish event in the trace is a
# build-finish. Use this after observing a build marker when the count of
# earlier build summaries is not fixed.
wait_for_build_finish () {
    wait_for_trace_jq_true '
      include "dune";
      [ .[] | buildEvents
      | select(.name == "build-start" or .name == "build-finish") ]
      | last
      | . != null and .name == "build-finish"' 500
}

make_fs_memo_project () {
    make_dune_project 2.0
    cat >dune <<-'EOF'
	(rule
	 (alias default)
	 (deps dep
	  (glob_files file-?)
	  (glob_files dir/file-?)
	  (glob_files dir/subdir/file-?))
	 (target result)
	 (action (system "\| echo Executing rule...
	               "\| echo %{deps}       |
	               "\|   tr ' ' '\n'      |
	               "\|   xargs -n 1       |
	               "\|   grep -v dep      |
	               "\|   xargs cat > result
	)))
	EOF
}

fs_memo_test () {
    local action="$1"
    local before between after

    echo "------------------------------------------"
    before=$(cat _build/default/result 2>/dev/null)
    # No initial targets: start the passive watch server only.
    # shellcheck disable=SC2119
    start_dune
    build . | grep -v Success
    # RPC completion can precede post-build cleanup and the watch-mode summary.
    wait_for_watch_build_summary 1 || return
    between=$(cat _build/default/result)
    bash -c "$action"
    build . | grep -v Success
    wait_for_watch_build_summary 2 || return
    stop_dune >> .#tmp
    after=$(cat _build/default/result)
    cat .#tmp
    echo "------------------------------------------"
    echo "result = '$before' -> '$between' -> '$after'"
    echo "------------------------------------------"
    # Ignore external paths (e.g. watched $PATH directories touched outside the test).
    dune trace cat \
      | jq -c 'select(.name == "fs_update") | .args | select(.path | test("^(/|[A-Za-z]:[/\\\\])") | not)' \
      | sort
    rm .#tmp
}

build_quiet () {
    with_timeout_quiet dune rpc build --wait "$@"
}

trace_jq() {
    dune trace cat 2>/dev/null | jq -rs "$@"
}

wait_for_trace_jq_true() {
    filter=$1
    iterations=${2:-200}
    while [ "$iterations" -gt 0 ]
    do
        if dune trace cat 2>/dev/null | jq -es "$filter" >/dev/null 2>&1
        then
            return 0
        fi
        iterations=$((iterations - 1))
        sleep 0.01
    done
    return 124
}

wait_for_runner_event_count() {
    event_name=$1
    count=$2
    wait_for_trace_jq_true \
        "include \"dune\"; runnerEventCount(\"$event_name\") >= $count"
}

wait_for_file () {
    until [ -e "$1" ]
    do
        sleep 0.01
    done
}

wait_for_file_with_timeout () {
    with_timeout_quiet dune_cmd wait-for-file-to-appear "$1"
}

file_status() {
  [ -e "$1" ] && echo "$1 exists" || echo "$1 missing"
}
