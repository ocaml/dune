open Stdune
open Dune_engine
module Bench = Core_bench.Bench

let fixture () =
  let dir = Temp.create Dir ~prefix:"dune-action" ~suffix:"bench" in
  Path.set_root (Path.External.cwd ());
  Path.Build.set_build_dir (Path.as_outside_build_dir_exn dir);
  let (_ : Path.t) = Dtemp.action_temp_dir () in
  Path.build (Path.Build.relative Path.Build.root "src")
;;

let targets ~kind dst =
  match kind with
  | `File -> Targets.Validated.file dst
  | `Dir ->
    let dirs = Path.Build.Set.singleton dst in
    (match Targets.validate (Targets.create ~files:Path.Build.Set.empty ~dirs) with
     | Valid targets -> targets
     | _ -> Code_error.raise "Invalid directory target in copy benchmark" [])
;;

let run_action input =
  let build_deps _ = Code_error.raise "Unexpected action dependencies" [] in
  let fiber =
    let open Fiber.O in
    let* result = Action_exec.exec input ~build_deps in
    Action_exec.Exec_result.ok_exn result
  in
  let iter () = Code_error.raise "Action benchmark blocked" [] in
  Fiber.run fiber ~iter
;;

let copy ~src ~kind =
  let root = Path.build Path.Build.root in
  let iteration = ref 0 in
  fun () ->
    incr iteration;
    let dst = Path.Build.relative Path.Build.root (sprintf "dst-%d" !iteration) in
    run_action
      { Action_exec.targets = Some (targets ~kind dst)
      ; root
      ; env = Env.initial
      ; rule_loc = Loc.none
      ; execution_parameters = Execution_parameters.builtin_default
      ; sandbox = None
      ; action = Action.copy src dst
      ; job_slots = 1
      }
;;

let copy_file bytes =
  let name = sprintf "copy_file:%d" bytes in
  Bench.Test.create_with_initialization ~name (fun `init ->
    let src = fixture () in
    Io.write_file_exn src (String.make bytes 'x');
    copy ~src ~kind:`File)
;;

let copy_dir name ~depth ~files_per_dir =
  Bench.Test.create_with_initialization ~name (fun `init ->
    let src = fixture () in
    let contents = String.make 128 'x' in
    let rec populate dir ~depth =
      Path.mkdir_p dir;
      for file = 1 to files_per_dir do
        Io.write_file_exn (Path.relative dir (sprintf "file-%d" file)) contents
      done;
      if depth > 0
      then
        for child = 1 to 2 do
          populate (Path.relative dir (sprintf "dir-%d" child)) ~depth:(depth - 1)
        done
    in
    populate src ~depth;
    copy ~src ~kind:`Dir)
;;

let () =
  let run_config =
    Bench.Run_config.create
      ~quota:(Num_calls 300)
      ~fork_each_benchmark:true
      ~verbosity:Quiet
      ()
  in
  Bench.bench
    ~run_config
    [ copy_file 128
    ; copy_file 65_536
    ; copy_dir "copy_dir (flat)" ~depth:0 ~files_per_dir:128
    ; copy_dir "copy_dir (nested)" ~depth:3 ~files_per_dir:8
    ]
;;
