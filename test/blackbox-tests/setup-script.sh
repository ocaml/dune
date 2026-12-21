jq() {
  command jq -L"$INSIDE_DUNE"/test/blackbox-tests "$@"
}

jq_dune() {
  local args=()
  local filter_set=0

  while [ "$#" -gt 0 ]
  do
    case "$1" in
      -L|-f|--from-file)
        args+=("$1" "$2")
        shift 2
        ;;
      --arg|--argjson|--slurpfile|--rawfile|--argfile)
        args+=("$1" "$2" "$3")
        shift 3
        ;;
      --)
        args+=("$1")
        shift
        ;;
      -*)
        args+=("$1")
        shift
        ;;
      *)
        if [ "$filter_set" -eq 0 ]
        then
          args+=("include \"dune\"; $1")
          filter_set=1
        else
          args+=("$1")
        fi
        shift
        ;;
    esac
  done

  jq "${args[@]}"
}

export XDG_CACHE_HOME="$PWD/.cache"
export XDG_CONFIG_HOME="$PWD/.config"
export XDG_DATA_HOME="$PWD/.local/share"
export XDG_STATE_HOME="$PWD/.local/state"
# Use sandbox-local data unless a test sets up a runtime directory.
unset XDG_RUNTIME_DIR

init_oxcaml_project() {
  cat > "dune-project" <<- EOF
	(lang dune 3.20)
	(using oxcaml 0.1)
	EOF
}

make_dune_project() {
  version="$1"
  cat > dune-project <<- EOF
	(lang dune $version)
	EOF
}

make_dune_project_with_package() {
  local version="$1"
  local package="$2"

  make_dune_project "$version"
  cat >> dune-project <<- EOF
	(package (name ${package}))
	EOF
}

make_dune_project_with_extension() {
  local dune_version="$1"
  local extension="$2"
  local extension_version="$3"

  make_dune_project "$dune_version"
  cat >> dune-project <<- EOF
	(using ${extension} ${extension_version})
	EOF
}

make_rocq_project() {
  make_dune_project_with_extension "$1" rocq "$2"
}

make_menhir_project() {
  make_dune_project_with_extension "$1" menhir "$2"
}

make_cinaps_project() {
  make_dune_project_with_extension "$1" cinaps "$2"
}

make_mdx_project() {
  make_dune_project_with_extension "$1" mdx "$2"
}

write_menhir_unit_parser_sources() {
  cat >lang/ast.ml <<-'EOF'
	type expr =
	  | Unit
	EOF
  cat >lang/parser.mly <<-'EOF'
	%token EOF
	%start <Ast.expr> expr
	%%
	expr:
	| EOF { Ast.Unit }
	EOF
}

make_menhir_parser_using_dep() {
  mkdir -p parser
  cat > parser/dune <<-'EOF'
	(library
	 (name parser)
	 (libraries dep))
	(menhir (modules grammar))
	EOF
  cat > parser/grammar.mly <<-'EOF'
	%token EOF
	%start <int> main
	%%
	main: EOF { Dep.value }
	EOF
}

write_menhir_merge_into_sources() {
  cat >lang/sub/tokens.mly <<-'EOF'
	%token <char> TOKEN
	%token EOF
	%%
	EOF
  cat >lang/sub/parser.mly <<-'EOF'
	%start <char list> main
	%%
	main:
	| c = TOKEN EOF { [c] }
	| c = TOKEN xs = main  { c :: xs }
	EOF
  cat >lang/sub/dune <<-'EOF'
	(menhir (modules tokens parser) (merge_into both))
	EOF
}

make_private_module_virtual_lib_fixture() {
  local modes="${1:-}"

  mkdir -p vlib impl
  {
    echo "(library"
    echo " (name vlib)"
    if [ -n "$modes" ]; then
      echo " ${modes}"
    fi
    echo " (public_name pkg.vlib)"
    echo " (virtual_modules virt)"
    echo " (private_modules helper))"
  } > vlib/dune
  cat > vlib/vlib.ml <<-'EOF'
	let run () = Virt.run () + Helper.value
	EOF
  cat > vlib/vlib.mli <<-'EOF'
	val run : unit -> int
	EOF
  cat > vlib/virt.mli <<-'EOF'
	val run : unit -> int
	EOF
  cat > vlib/helper.ml <<-'EOF'
	let value = 42
	EOF

  {
    echo "(library"
    echo " (name impl)"
    if [ -n "$modes" ]; then
      echo " ${modes}"
    fi
    echo " (public_name pkg.impl)"
    echo " (implements pkg.vlib))"
  } > impl/dune
  cat > impl/virt.ml <<-'EOF'
	let run () = 1
	EOF
}

make_hello_ppx_runtime_fixture() {
  local mode="${1:-byte}"

  mkdir hello
  if [ "$mode" = "melange" ]; then
    cat > hello/dune <<-'EOF'
	(library (name hello) (modes melange))
	EOF
  else
    cat > hello/dune <<-'EOF'
	(library (name hello))
	EOF
  fi
  cat > hello/hello.ml <<-'EOF'
	type t = int
	EOF

  mkdir hello_ppx
  cat > hello_ppx/dune <<-'EOF'
	(library
	 (name hello_ppx)
	 (kind ppx_rewriter)
	 (ppx_runtime_libraries hello)
	 (ppx.driver (main Hello_ppx.main)))
	EOF
  cat > hello_ppx/hello_ppx.ml <<-'EOF'
	let main () =
	  let out = ref "" in
	  let args =
	    [ ("-o", Arg.Set_string out, "")
	    ; ("--impl", Arg.Set_string (ref ""), "")
	    ; ("--as-ppx", Arg.Set (ref false), "")
	    ; ("--cookie", Arg.Set (ref false), "")
	EOF
  if [ "$mode" = "melange" ]; then
    cat >> hello_ppx/hello_ppx.ml <<-'EOF'
	    ; ("-loc-filename", Arg.String ignore, "")
	EOF
  fi
  cat >> hello_ppx/hello_ppx.ml <<-'EOF'
	    ]
	  in
	  let anon _ = () in
	  Arg.parse (Arg.align args) anon "";
	  close_out (open_out !out)
	EOF
}

make_trivial_ocamllex() {
  cat > "$1" <<-'EOF'
	{
	}
	rule lex = parse
	  | _   { true  }
	  | eof { false }
	EOF
}

make_two_context_workspace() {
  local version="${1:-3.13}"
  local name="${2:-alt-context}"

  cat > dune-workspace <<- EOF
	(lang dune ${version})
	
	(context default)
	
	(context
	 (default
	  (name ${name})))
	EOF
}

odoc_detect_syntax() {
  if grep -q '>sig<' "$1"
  then
    echo it is ocaml
  elif grep -q '{ ... }' "$1"
  then
    echo it is reason
  else
    echo it is unknown
  fi
}

query_ocaml_merlin() {
  file="$1"
  shift
  query=$(mktemp "${TMPDIR:-.}/merlin-query.XXXXXX")
  printf '(File "%s")\n' "$file" | dune internal sexp-to-csexp > "$query"
  dune ocaml-merlin "$@" < "$query"
  rm -f "$query"
}

query_ocaml_merlin_pp() {
  output=$(mktemp "${TMPDIR:-.}/merlin-output.XXXXXX")
  query_ocaml_merlin "$@" > "$output"
  dune internal sexp-pp --format=csexp "$output"
  rm -f "$output"
}

make_dir_with_dune() {
  path="$1"
  mkdir -p "$path"
  cat > "$path/dune"
}

make_dummy_intf() {
  dir="$1"
  name="$2"
  cat >> "$dir/$name.mli" <<- EOF
	type t
	val f : t -> unit
	EOF
}

make_dummy_impl() {
  dir="$1"
  name="$2"
  cat >> "$dir/$name.ml" <<- EOF
	type t = int
	let f _ = ()
	EOF
}

target_cmi() {
  echo "./$1/.$1.objs/byte/$1.cmi"
}

build_target_cmi() {
  echo "./_build/default/$1/.$1.objs/byte/$1.cmi"
}

# Git related helper scripts

# These variables are used by Git and set here so the name and email of the
# committer stay the same between different runs
export GIT_AUTHOR_NAME="Test Name"
export GIT_AUTHOR_EMAIL="test@example.com"
export GIT_COMMITTER_NAME="${GIT_AUTHOR_NAME}"
export GIT_COMMITTER_EMAIL="${GIT_AUTHOR_EMAIL}"
# Set various GIT variables to ensure git behaves as "default" as possible in the tests
export GIT_CONFIG_GLOBAL="/dev/null"
export GIT_CONFIG_SYSTEM="/dev/null"

timeout="$(command -v timeout || echo gtimeout)"

export DUNE_RUNNING=0

# Called from cram tests with optional dune build arguments.
# shellcheck disable=SC2120
start_dune () {
    ( (dune build "$@" --passive-watch-mode > .#dune-output 2>&1) || (echo exit $? >> .#dune-output) ) &
    DUNE_PID=$!;
    export DUNE_RUNNING=1;
    wait_for_rpc_server
}

with_timeout () {
    $timeout 10 "$@"
    exit_code=$?
    if [ "$exit_code" = 124 ]
    then
        echo Timed out
        cat .#dune-output
    else
        return "$exit_code"
    fi
}

with_timeout_quiet () {
    output=$(mktemp)
    $timeout 10 "$@" >"$output" 2>&1
    exit_code=$?
    if [ "$exit_code" = 124 ]
    then
        echo Timed out
        cat "$output"
        cat .#dune-output
    elif [ "$exit_code" != 0 ]
    then
        cat "$output"
    fi
    rm -f "$output"
    return "$exit_code"
}

shutdown_dune () {
    with_timeout dune shutdown
}

shutdown_dune_quiet () {
    with_timeout_quiet dune shutdown
}

wait_for_dune_exit () {
    # bash may forget the pid of a background job (pid aliasing bug), which
    # makes wait reject it. Poll for the process instead.
    wait_for_pid_to_exit_with_timeout "$DUNE_PID" 1000
}

wait_for_pid_to_exit_with_timeout () {
    pid=$1
    iterations=$2
    while kill -0 "$pid" 2>/dev/null
    do
        if [ "$iterations" = 0 ]
        then
            return 124
        fi
        iterations=$((iterations - 1))
        sleep 0.01
    done
}

wait_for_line_count_with_timeout () {
    local output="$1" line="$2" count="$3" iterations="$4"
    local matches
    while true
    do
        matches=$(grep -cx "$line" "$output" 2>/dev/null || true)
        if [ "${matches:-0}" -ge "$count" ]
        then
            return 0
        fi
        if [ "$iterations" = 0 ]
        then
            return 124
        fi
        iterations=$((iterations - 1))
        sleep 0.01
    done
}

wait_for_line_with_timeout () {
    wait_for_line_count_with_timeout "$1" "$2" 1 "$3"
}

stop_dune () {
    shutdown_dune;
    wait_for_dune_exit;
    cat .#dune-output;
}

build () {
    with_timeout dune rpc build --wait "$@"
}

stop_dune_quiet () {
    shutdown_dune_quiet;
    wait_for_dune_exit_with_timeout;
}

wait_for_rpc_server () {
    with_timeout_quiet dune rpc ping --wait
}

summarize_rpc_trace () {
    dune trace cat | jq -r '
      select(.cat == "rpc")
      | if .name == "accept"
           and .args.stage == "stop"
           and .args.status == "close"
        then "accept stop close"
        elif .name == "accept"
             and .args.stage == "stop"
             and (.args | has("error"))
        then "accept stop error"
        elif .name == "startup-failure"
        then "startup failure"
        elif .name == "request" and .args.meth == "build"
        then "build \(.args.stage)"
        elif .name == "shutdown"
        then "shutdown \(.args.stage)"
        else empty
        end'
}

trace_rocq_flags () {
    local target="${1}"

    dune clean
    dune build "${target}"
    dune trace cat | jq_dune -c 'rocqFlags'
}

wait_for_dune_exit_with_timeout () {
    exit_code=0
    wait_for_pid_to_exit_with_timeout "$DUNE_PID" 200 || exit_code=$?
    if [ "$exit_code" = 124 ]
    then
        summarize_rpc_trace
    fi
    return "$exit_code"
}

censor() {
  # Strip $PWD first so that sandbox hashes in the cram test's own path
  # aren't caught as digests. Each unique remaining digest gets a distinct
  # label ($DIGEST when unique, $DIGEST1/$DIGEST2/etc. when multiple).
  # shellcheck disable=SC2016
  dune_cmd subst "$PWD" '$PWD' \
    | dune_cmd subst-unique '[0-9a-f]{32}' '$DIGEST' \
    | dune_cmd subst-unique '\.cinaps\.[0-9a-f]{8}' '.cinaps.$CINAPS'
}

# Print PATH-like entries in $1 that aren't in $2, preserving their
# order in $1. Assumes ":" as the separator.
env_added() {
  tr ':' '\n' <<< "$1" | grep -vFxf <(tr ':' '\n' <<< "$2")
}
