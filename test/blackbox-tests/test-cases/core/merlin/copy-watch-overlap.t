A rule rejected before cache lookup leaves foo.ml untouched. An unrelated
successful watch request must not publish the rejected mapping.

  $ make_dune_project 3.16
  $ export DUNE_CACHE=disabled DUNE_SANDBOX=none
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ lookup () { query_ocaml_merlin_pp "$1" | grep -E 'UNIT_NAME|ERROR'; }
  $ lookup input.txt
   (UNIT_NAME foo)

The first request builds foo.ml and slow. Hold back other.txt until the
second request starts, then let only the second request finish. The
optional diff is invalid because corrected is a source file.

  $ export DUNE_CONFIG__LANDLOCK=disabled
  $ touch corrected
  $ sync_dir=$(mktemp -d)
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (target foo.ml)
  >  (action (progn (copy# other.txt foo.ml) (diff? input.txt corrected))))
  > (rule (target other.txt)
  >  (action (bash "until test -f '$sync_dir/go'; do sleep 0.02; done; touch other.txt")))
  > (rule (target slow)
  >  (action (bash "touch '$sync_dir/started'; until test -f '$sync_dir/release'; do sleep 0.02; done; touch slow")))
  > (rule (target ready)
  >  (action (bash "touch '$sync_dir/go'; until test -f '$sync_dir/finish'; do sleep 0.02; done; touch ready")))
  > EOF
  $ start_dune -j 4 --error-reporting=early
  $ dune rpc build --wait foo.ml slow > "$sync_dir/first" 2>&1 &
  $ first=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/started"
  $ dune rpc build --wait ready > "$sync_dir/second" 2>&1 &
  $ second=$!
  $ wait_for_line_with_timeout .#dune-output \
  >   'Error: Optional diff action cannot consume corrected in an unsandboxed rule' 300
  $ touch "$sync_dir/finish"
  $ wait_for_pid_to_exit_with_timeout "$second" 300
  $ cat "$sync_dir/second"
  Success
  $ cat _build/default/foo.ml
  # 1 "input.txt"
  let value = 42
  $ lookup input.txt
   (UNIT_NAME foo)
  $ lookup other.txt
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))

The first request failing must also leave the original mapping intact.

  $ touch "$sync_dir/release"
  $ wait_for_pid_to_exit_with_timeout "$first" 300
  $ cat "$sync_dir/first"
  Failure
  $ stop_dune_quiet
  $ lookup other.txt
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
  $ lookup input.txt
   (UNIT_NAME foo)
