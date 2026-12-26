open Lwt.Syntax

type options =
  { endpoint : string
  ; instance_name : string
  ; headers : (string * string) list
  ; platform : (string * string) list
  ; ca_cert : string option
  ; skip_cache_lookup : bool
  ; do_not_cache : bool
  ; check_capabilities : bool
  ; rpc_fd : int option
  ; trace_fd : int option
  ; name : string
  }

let usage =
  {|Usage: dune-reapi [OPTIONS]

Bazel Remote Execution API (REAPI v2) action runner for Dune.

Options:
  --endpoint URI         REAPI v2 gRPC endpoint (grpc://... or grpcs://...)
                         [env: DUNE_REAPI_ENDPOINT]
  --instance-name NAME   REAPI instance name (default: "")
                         [env: DUNE_REAPI_INSTANCE_NAME]
  --header KEY=VALUE     Extra gRPC metadata header (repeatable; alias: -H)
  --platform KEY=VALUE   REAPI Platform property (repeatable)
  --ca-cert PATH         PEM CA certificate bundle for grpcs:// verification
                         [env: DUNE_REAPI_CA_CERT]
  --skip-cache-lookup    Set skip_cache_lookup=true on Execute requests
  --do-not-cache         Set do_not_cache=true on Actions
  --check-capabilities   Query Capabilities.GetCapabilities and exit
  --rpc-fd FD            Inherited socketpair file descriptor from Dune
  --trace-fd FD          Inherited trace file descriptor from Dune
  --name NAME            Action runner name (default: remote-action-runner)
  -h, --help             Show this help message
|}
;;

let non_empty_opt = function
  | Some "" | None -> None
  | Some _ as s -> s
;;

let parse_kv s =
  match Stdune.String.lsplit2 s ~on:'=' with
  | None -> Error (Printf.sprintf "expected KEY=VALUE, got %S" s)
  | Some (k, v) ->
    let k = String.trim k in
    if Stdune.String.is_empty k
    then Error (Printf.sprintf "empty key in %S" s)
    else Ok (k, v)
;;

let split_eq_arg arg =
  if String.length arg > 2 && Stdune.String.starts_with ~prefix:"--" arg
  then (
    match Stdune.String.lsplit2 arg ~on:'=' with
    | None -> arg, None
    | Some (flag, v) -> flag, Some v)
  else arg, None
;;

let parse_argv argv =
  let ( let* ) = Result.bind in
  let endpoint = ref (non_empty_opt (Sys.getenv_opt "DUNE_REAPI_ENDPOINT")) in
  let instance_name =
    ref (Option.value ~default:"" (Sys.getenv_opt "DUNE_REAPI_INSTANCE_NAME"))
  in
  let headers = ref [] in
  let platform = ref [] in
  let ca_cert = ref (non_empty_opt (Sys.getenv_opt "DUNE_REAPI_CA_CERT")) in
  let skip_cache_lookup = ref false in
  let do_not_cache = ref false in
  let check_capabilities = ref false in
  let rpc_fd = ref None in
  let trace_fd = ref None in
  let name = ref "remote-action-runner" in
  let len = Array.length argv in
  let rec loop i =
    if i >= len
    then (
      match !endpoint with
      | None -> Error "missing required option --endpoint (or DUNE_REAPI_ENDPOINT)"
      | Some endpoint ->
        Ok
          (`Run
              { endpoint
              ; instance_name = !instance_name
              ; headers = List.rev !headers
              ; platform = List.rev !platform
              ; ca_cert = !ca_cert
              ; skip_cache_lookup = !skip_cache_lookup
              ; do_not_cache = !do_not_cache
              ; check_capabilities = !check_capabilities
              ; rpc_fd = !rpc_fd
              ; trace_fd = !trace_fd
              ; name = !name
              }))
    else (
      let flag, inline_val = split_eq_arg argv.(i) in
      let take_value () =
        match inline_val with
        | Some v -> Ok (v, i + 1)
        | None when i + 1 < len -> Ok (argv.(i + 1), i + 2)
        | None -> Error (Printf.sprintf "option %s requires an argument" flag)
      in
      let take_int () =
        let* s, next = take_value () in
        match int_of_string_opt s with
        | Some n when n >= 0 -> Ok (n, next)
        | _ -> Error (Printf.sprintf "invalid integer %S for %s" s flag)
      in
      let flag_val f =
        let* v, next = take_value () in
        f v;
        loop next
      in
      let flag_kv dst =
        let* v, next = take_value () in
        let* kv = parse_kv v in
        dst := kv :: !dst;
        loop next
      in
      let flag_int dst =
        let* n, next = take_int () in
        dst := Some n;
        loop next
      in
      let flag_bool dst =
        match inline_val with
        | Some v ->
          Error (Printf.sprintf "flag %s does not accept an argument (%S)" flag v)
        | None ->
          dst := true;
          loop (i + 1)
      in
      match flag with
      | "-h" | "--help" -> Ok `Help
      | "--endpoint" -> flag_val (fun v -> endpoint := non_empty_opt (Some v))
      | "--instance-name" -> flag_val (fun v -> instance_name := v)
      | "--header" | "-H" -> flag_kv headers
      | "--platform" -> flag_kv platform
      | "--ca-cert" -> flag_val (fun v -> ca_cert := non_empty_opt (Some v))
      | "--skip-cache-lookup" -> flag_bool skip_cache_lookup
      | "--do-not-cache" -> flag_bool do_not_cache
      | "--check-capabilities" -> flag_bool check_capabilities
      | "--rpc-fd" -> flag_int rpc_fd
      | "--trace-fd" -> flag_int trace_fd
      | "--name" -> flag_val (fun v -> name := v)
      | other -> Error (Printf.sprintf "unknown option %S" other))
  in
  loop 1
;;

let run_options
      { endpoint = endpoint_str
      ; instance_name
      ; headers
      ; platform
      ; ca_cert
      ; skip_cache_lookup
      ; do_not_cache
      ; check_capabilities
      ; rpc_fd
      ; trace_fd
      ; name
      }
  =
  let trace =
    match trace_fd with
    | Some fd when fd > 2 && Some fd <> rpc_fd ->
      let ufd : Unix.file_descr = Obj.magic fd in
      Trace.create ~runner_name:name ufd
    | _ -> Trace.disabled
  in
  let close_trace () = Trace.close trace in
  match Grpc_client.parse_endpoint endpoint_str with
  | Error msg ->
    close_trace ();
    Printf.eprintf "dune-reapi: %s\n%!" msg;
    2
  | Ok endpoint ->
    let mode =
      if check_capabilities
      then Ok `Check_capabilities
      else (
        match rpc_fd with
        | Some fd -> Ok (`Worker fd)
        | None ->
          Printf.eprintf
            "dune-reapi: --rpc-fd is required unless --check-capabilities is specified.\n\
             %!";
          Error 2)
    in
    (match mode with
     | Error code ->
       close_trace ();
       code
     | Ok mode ->
       let config =
         { Reapi_client.endpoint
         ; instance_name
         ; headers
         ; platform
         ; ca_cert
         ; skip_cache_lookup
         ; do_not_cache
         }
       in
       let client = Reapi_client.create ~trace config in
       Lwt_main.run
         (Lwt.finalize
            (fun () ->
               match mode with
               | `Check_capabilities ->
                 let+ res = Reapi_client.get_capabilities client in
                 (match res with
                  | Error msg ->
                    Printf.eprintf "dune-reapi: GetCapabilities failed: %s\n%!" msg;
                    1
                  | Ok caps ->
                    let exec_enabled =
                      match caps.execution_capabilities with
                      | Some { exec_enabled; _ } -> exec_enabled
                      | None -> false
                    in
                    let max_batch =
                      match caps.cache_capabilities with
                      | Some { max_batch_total_size_bytes; _ } ->
                        max_batch_total_size_bytes
                      | None -> 0
                    in
                    Printf.printf
                      "REAPI server reachable: %s (exec_enabled=%b, \
                       max_batch_total_size_bytes=%d)\n\
                       %!"
                      endpoint_str
                      exec_enabled
                      max_batch;
                    0)
               | `Worker rpc_fd ->
                 Lwt.catch
                   (fun () ->
                      let+ () = Worker.run ~name ~rpc_fd ~client in
                      0)
                   (fun exn ->
                      Printf.eprintf
                        "dune-reapi: worker error: %s\n%!"
                        (Printexc.to_string exn);
                      Lwt.return 1))
            (fun () ->
               let+ () = Reapi_client.close client in
               close_trace ())))
;;

let main () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  match parse_argv Sys.argv with
  | Ok `Help ->
    print_string usage;
    exit 0
  | Error msg ->
    Printf.eprintf "dune-reapi: %s\n\n%s%!" msg usage;
    exit 2
  | Ok (`Run opts) -> exit (run_options opts)
;;
