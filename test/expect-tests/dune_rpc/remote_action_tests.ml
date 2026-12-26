open Stdune
module Remote_action = Dune_rpc.Private.Remote_action

let parse_csexp s =
  match Csexp.parse_string s with
  | Ok sexp -> sexp
  | Error (pos, msg) ->
    Code_error.raise "csexp parse error" [ "pos", Dyn.int pos; "msg", Dyn.string msg ]
;;

let of_sexp_exn conv sexp =
  match Conv.of_sexp conv sexp with
  | Ok v -> v
  | Error err -> Code_error.raise "conv decode failed" [ "error", Conv.dyn_of_error err ]
;;

let inline_file_equal
      { Remote_action.Inline_file.path = p1; content = c1; executable = e1 }
      { Remote_action.Inline_file.path = p2; content = c2; executable = e2 }
  =
  String.equal p1 p2 && String.equal c1 c2 && Bool.equal e1 e2
;;

let output_target_equal a b =
  match a, b with
  | Remote_action.Output_target.Capture, Remote_action.Output_target.Capture -> true
  | Ignore, Ignore -> true
  | File { path = p1; executable = e1 }, File { path = p2; executable = e2 } ->
    String.equal p1 p2 && Bool.equal e1 e2
  | _ -> false
;;

let stderr_target_equal a b =
  match a, b with
  | Remote_action.Stderr_target.Same_as_stdout, Remote_action.Stderr_target.Same_as_stdout
    -> true
  | Output o1, Output o2 -> output_target_equal o1 o2
  | _ -> false
;;

let exec_rule_equal
      { Remote_action.Request.Exec_rule.run_id
      ; rule_digest
      ; output_root
      ; working_dir
      ; prog
      ; args
      ; env
      ; input_files
      ; input_dirs
      ; input_copies
      ; input_inlines
      ; stdout_to
      ; stderr_to
      ; output_files
      ; output_directories
      ; do_not_cache
      ; skip_cache_lookup
      }
      { Remote_action.Request.Exec_rule.run_id = run_id'
      ; rule_digest = rule_digest'
      ; output_root = output_root'
      ; working_dir = working_dir'
      ; prog = prog'
      ; args = args'
      ; env = env'
      ; input_files = input_files'
      ; input_dirs = input_dirs'
      ; input_copies = input_copies'
      ; input_inlines = input_inlines'
      ; stdout_to = stdout_to'
      ; stderr_to = stderr_to'
      ; output_files = output_files'
      ; output_directories = output_directories'
      ; do_not_cache = do_not_cache'
      ; skip_cache_lookup = skip_cache_lookup'
      }
  =
  let pair_equal (k1, v1) (k2, v2) = String.equal k1 k2 && String.equal v1 v2 in
  Int.equal run_id run_id'
  && String.equal rule_digest rule_digest'
  && String.equal output_root output_root'
  && String.equal working_dir working_dir'
  && String.equal prog prog'
  && List.equal String.equal args args'
  && List.equal pair_equal env env'
  && List.equal String.equal input_files input_files'
  && List.equal String.equal input_dirs input_dirs'
  && List.equal pair_equal input_copies input_copies'
  && List.equal inline_file_equal input_inlines input_inlines'
  && output_target_equal stdout_to stdout_to'
  && stderr_target_equal stderr_to stderr_to'
  && List.equal String.equal output_files output_files'
  && List.equal String.equal output_directories output_directories'
  && Bool.equal do_not_cache do_not_cache'
  && Bool.equal skip_cache_lookup skip_cache_lookup'
;;

let%expect_test "Remote_action Csexp protocol roundtrip" =
  let reqs =
    [ { Remote_action.Request.Exec_rule.run_id = 3
      ; rule_digest = "abc123"
      ; output_root = "/tmp/_build"
      ; working_dir = "default"
      ; prog = "/usr/bin/ocamlopt"
      ; args = [ "-c"; "foo.ml" ]
      ; env = [ "OCAMLPARAM", "_"; "PATH", "/usr/bin" ]
      ; input_files = [ "default/foo.ml" ]
      ; input_dirs = [ "default/sub" ]
      ; input_copies = [ "default/copied.ml", "/tmp/other/src.ml" ]
      ; input_inlines =
          [ { path = "default/sub/in.txt"; content = "hello\n"; executable = false } ]
      ; stdout_to = File { path = "default/out.txt"; executable = false }
      ; stderr_to = Output Capture
      ; output_files = [ "default/foo.cmx"; "default/foo.o" ]
      ; output_directories = [ "default/outdir" ]
      ; do_not_cache = true
      ; skip_cache_lookup = false
      }
    ; { Remote_action.Request.Exec_rule.run_id = 4
      ; rule_digest = "def456"
      ; output_root = "/tmp/_build2"
      ; working_dir = ""
      ; prog = "default/tool.exe"
      ; args = []
      ; env = []
      ; input_files = []
      ; input_dirs = []
      ; input_copies = []
      ; input_inlines = []
      ; stdout_to = Ignore
      ; stderr_to = Same_as_stdout
      ; output_files = []
      ; output_directories = []
      ; do_not_cache = false
      ; skip_cache_lookup = true
      }
    ]
  in
  List.iteri reqs ~f:(fun i req ->
    let sexp = Conv.to_sexp Remote_action.Request.Exec_rule.sexp req in
    let parsed = parse_csexp (Csexp.to_string sexp) in
    let req' = of_sexp_exn Remote_action.Request.Exec_rule.sexp parsed in
    Printf.printf "req[%d] equal=%b\n" i (exec_rule_equal req req'));
  let outcomes =
    [ Remote_action.Request.Exec_rule.Completed
        { exit_code = 0
        ; stdout = "ok\n"
        ; stderr = ""
        ; cached = true
        ; trace_args = [ "action_digest", "deadbeef/12" ]
        }
    ; Timed_out { stdout = "partial"; stderr = "err" }
    ; Cancelled
    ; Failed "boom"
    ]
  in
  List.iter outcomes ~f:(fun outcome ->
    let sexp = Conv.to_sexp Remote_action.Request.Exec_rule.outcome_sexp outcome in
    let parsed = parse_csexp (Csexp.to_string sexp) in
    let out' = of_sexp_exn Remote_action.Request.Exec_rule.outcome_sexp parsed in
    match out' with
    | Completed { exit_code; stdout; stderr; cached; trace_args } ->
      Printf.printf
        "completed: exit=%d stdout=%S stderr=%S cached=%b trace=%d\n"
        exit_code
        stdout
        stderr
        cached
        (List.length trace_args)
    | Timed_out { stdout; stderr } ->
      Printf.printf "timed_out: stdout=%S stderr=%S\n" stdout stderr
    | Cancelled -> Printf.printf "cancelled\n"
    | Failed msg -> Printf.printf "failed: %S\n" msg);
  [%expect
    {|
    req[0] equal=true
    req[1] equal=true
    completed: exit=0 stdout="ok\n" stderr="" cached=true trace=1
    timed_out: stdout="partial" stderr="err"
    cancelled
    failed: "boom"
    |}]
;;
