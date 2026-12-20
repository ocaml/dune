open Stdune
module Process = Dune_engine.Process
open Dune_scheduler

module Console = struct
  include Console

  let printf fmt = printf ("[Bench] " ^^ fmt)
end

module Output = struct
  type bench =
    { name : string
    ; metrics : (string * Json.t * string) list
    }

  let json_of_bench { name; metrics } : Json.t =
    let metrics =
      List.map metrics ~f:(fun (name, value, units) ->
        Json.assoc
          [ "name", Json.string name; "value", value; "units", Json.string units ])
    in
    Json.assoc [ "name", Json.string name; "metrics", Json.list metrics ]
  ;;

  type t =
    { config : (string * Json.t) list
    ; version : int
    ; results : bench list
    }

  let to_json { config; version; results } : Json.t =
    let assoc = [ "results", Json.list (List.map results ~f:json_of_bench) ] in
    let assoc = ("version", Json.int version) :: assoc in
    let assoc =
      match config with
      | [] -> assoc
      | _ :: _ -> ("config", Json.assoc config) :: assoc
    in
    Json.assoc assoc
  ;;
end

let git =
  lazy
    (let path = Env.get Env.initial Env.Var._PATH |> Option.value_exn |> Bin.parse_path in
     Bin.which ~path "git" |> Option.value_exn)
;;

let dune = Path.of_string (Filename.concat Fpath.initial_cwd Sys.argv.(1))
let output_limit = Dune_engine.Execution_parameters.Action_output_limit.default
let make_stdout () = Process.Io.make_stdout ~output_on_success:Swallow ~output_limit
let make_stderr () = Process.Io.make_stderr ~output_on_success:Swallow ~output_limit

module Package = struct
  type t =
    { org : string
    ; name : string
    }

  let uri { org; name } = sprintf "https://github.com/%s/%s" org name

  let clone t =
    let stdout_to = make_stdout () in
    let stderr_to = make_stderr () in
    let stdin_from = Process.Io.(null In) in
    Process.run
      Strict
      ~display:Quiet
      ~stdout_to
      ~stderr_to
      ~stdin_from
      (Lazy.force git)
      [ "clone"; uri t ]
  ;;
end

let duniverse = [ { Package.org = "ocaml"; name = "dune" } ]

let prepare_workspace () =
  Fiber.parallel_iter duniverse ~f:(fun (pkg : Package.t) ->
    Fpath.rm_rf pkg.name;
    Console.printf "cloning %s/%s" pkg.org pkg.name;
    Fiber.finalize_now
      (fun () -> Package.clone pkg)
      ~finally:(fun () -> Console.printf "finished cloning %s/%s" pkg.org pkg.name))
;;

let dune_build ~name =
  let stdin_from = Process.(Io.null In) in
  let stdout_to = make_stdout () in
  let stderr_to = make_stderr () in
  let gc_dump = Temp.create File ~prefix:"gc_stat" ~suffix:name in
  let open Fiber.O in
  (* Build with timings and gc stats *)
  let+ times =
    Process.run_with_times
      Strict
      dune
      ~display:Quiet
      ~stdin_from
      ~stdout_to
      ~stderr_to
      [ "build"
      ; "@install"
      ; "--release"
      ; "--cache" (* explicitly disable cache *)
      ; "disabled"
      ; "--dump-gc-stats"
      ; Path.to_string gc_dump
      ]
  in
  (* Read the gc stats from the dump file *)
  let gc =
    Dune_lang.Parser.parse_string
      ~mode:Single
      ~fname:(Path.to_string gc_dump)
      (Io.read_file_exn gc_dump)
    |> Dune_lang.Decoder.parse Dune_util.Gc.decode Univ_map.empty
  in
  times, gc
;;

let run_bench () =
  let open Fiber.O in
  let* clean = dune_build ~name:"clean" in
  let+ zero =
    let rec zero acc n =
      if n = 0
      then Fiber.return (List.rev acc)
      else
        let* time = dune_build ~name:("zero" ^ string_of_int n) in
        zero (time :: acc) (pred n)
    in
    zero [] 5
  in
  clean, zero
;;

(** Display all clean and null builds with a few exceptions:

    - fragments - not consistent between builds
    - stack_size - not very useful
    - forced_collections - only available in OCaml >= 4.12 *)
let metrics : (string * string * (Proc.Times.t -> Gc.stat -> Json.t)) list =
  let resource_usage (times : Proc.Times.t) =
    (* We default to 0 for the other processor times since they are rarely None in
       practice. *)
    Option.value times.resource_usage ~default:Proc.Resource_usage.zero
  in
  let float (f : Proc.Times.t -> Gc.stat -> float) times gc = Json.float (f times gc) in
  let int (f : Proc.Times.t -> Gc.stat -> int) times gc = Json.int (f times gc) in
  [ "Build Time", "Seconds", float (fun t _ -> Time.Span.to_secs t.elapsed_time)
  ; "Minor Words", "Approx. Words", float (fun _ gc -> gc.minor_words)
  ; "Promoted Words", "Approx. Words", float (fun _ gc -> gc.promoted_words)
  ; "Major Words", "Approx. Words", float (fun _ gc -> gc.major_words)
  ; "Minor Collections", "Collections", int (fun _ gc -> gc.minor_collections)
  ; "Major Collections", "Collections", int (fun _ gc -> gc.major_collections)
  ; "Heap Words", "Words", int (fun _ gc -> gc.heap_words)
  ; "Heap Chunks", "Chunks", int (fun _ gc -> gc.heap_chunks)
  ; "Live Words", "Words", int (fun _ gc -> gc.live_words)
  ; "Live Blocks", "Blocks", int (fun _ gc -> gc.live_blocks)
  ; "Free Words", "Words", int (fun _ gc -> gc.free_words)
  ; "Free Blocks", "Blocks", int (fun _ gc -> gc.free_blocks)
  ; "Largest Free", "Words", int (fun _ gc -> gc.largest_free)
  ; "Compactions", "Compactions", int (fun _ gc -> gc.compactions)
  ; "Top Heap Words", "Words", int (fun _ gc -> gc.top_heap_words)
  ; ( "User CPU Time"
    , "Seconds"
    , float (fun t _ -> Time.Span.to_secs (resource_usage t).user_cpu_time) )
  ; ( "System CPU Time"
    , "Seconds"
    , float (fun t _ -> Time.Span.to_secs (resource_usage t).system_cpu_time) )
  ]
;;

let format_results ~size ~clean:(clean_times, clean_gc) ~zero =
  { Output.name = "Misc"; metrics = [ "Size of _boot/dune.exe", Json.int size, "Bytes" ] }
  :: List.map metrics ~f:(fun (what, units, get) ->
    { Output.name = what
    ; metrics =
        [ "[Clean] " ^ what, get clean_times clean_gc, units
        ; ( "[Null] " ^ what
          , Json.list (List.map zero ~f:(fun (times, gc) -> get times gc))
          , units )
        ]
    })
;;

let () =
  Log.init No_log_file;
  let dir = Temp.create Dir ~prefix:"dune" ~suffix:"bench" in
  Sys.chdir (Path.to_string dir);
  Path.as_external dir |> Option.value_exn |> Path.set_root;
  Path.Build.set_build_dir (Path.Outside_build_dir.of_string "_build");
  let config =
    Clflags.display := Quiet;
    { Scheduler.Config.concurrency = 10
    ; print_ctrl_c_warning = false
    ; watch_exclusions = []
    }
  in
  let size =
    let stat : Unix.stats = Unix.stat (Path.to_string dune) in
    stat.st_size
  in
  let results =
    Scheduler.Run.go config
    @@ fun () ->
    let open Fiber.O in
    (* Prepare the workspace *)
    let* () = prepare_workspace () in
    (* Build the clean and null builds *)
    Console.printf "Building clean and null builds";
    let+ clean, zero = run_bench () in
    Console.printf "Finished building clean and null builds";
    (* Return the bench results *)
    format_results ~size ~clean ~zero
  in
  let version = 4 in
  let output = { Output.config = []; version; results } in
  print_string (Json.to_string (Output.to_json output));
  flush stdout
;;
