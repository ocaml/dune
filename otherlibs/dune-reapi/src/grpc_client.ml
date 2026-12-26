open Lwt.Syntax

type endpoint =
  { scheme : [ `Grpc | `Grpcs ]
  ; host : string
  ; port : int
  }

let parse_endpoint raw =
  let ( let* ) = Result.bind in
  let s = String.trim raw in
  let* idx =
    match String.index_opt s ':' with
    | Some idx
      when idx + 3 <= String.length s && String.equal (String.sub s (idx + 1) 2) "//" ->
      Ok idx
    | _ ->
      Error
        (Printf.sprintf
           "missing scheme in gRPC endpoint %S (use grpc:// or grpcs://)"
           raw)
  in
  let* scheme, default_port =
    match String.lowercase_ascii (String.sub s 0 idx) with
    | "grpc" | "http" -> Ok (`Grpc, 80)
    | "grpcs" | "https" -> Ok (`Grpcs, 443)
    | other -> Error (Printf.sprintf "unsupported gRPC URI scheme %S" other)
  in
  let rest = String.sub s (idx + 3) (String.length s - idx - 3) in
  let authority =
    match String.index_opt rest '/' with
    | Some slash -> String.sub rest 0 slash
    | None -> rest
  in
  let parse_port port_str =
    match int_of_string_opt port_str with
    | Some p when p > 0 && p <= 65535 -> Ok p
    | _ -> Error (Printf.sprintf "invalid port %S in gRPC endpoint %S" port_str raw)
  in
  if String.length authority = 0
  then Error (Printf.sprintf "missing host in gRPC endpoint %S" raw)
  else if authority.[0] = '['
  then
    let* close =
      match String.index_opt authority ']' with
      | Some close -> Ok close
      | None -> Error (Printf.sprintf "unclosed IPv6 host in gRPC endpoint %S" raw)
    in
    let host = String.sub authority 1 (close - 1) in
    if String.length host = 0
    then Error (Printf.sprintf "missing host in gRPC endpoint %S" raw)
    else if close + 1 = String.length authority
    then Ok { scheme; host; port = default_port }
    else if authority.[close + 1] = ':'
    then
      let* port =
        parse_port
          (String.sub authority (close + 2) (String.length authority - close - 2))
      in
      Ok { scheme; host; port }
    else Error (Printf.sprintf "invalid authority in gRPC endpoint %S" raw)
  else (
    match String.rindex_opt authority ':' with
    | None -> Ok { scheme; host = authority; port = default_port }
    | Some colon ->
      let host = String.sub authority 0 colon in
      if String.length host = 0
      then Error (Printf.sprintf "missing host in gRPC endpoint %S" raw)
      else
        let* port =
          parse_port
            (String.sub authority (colon + 1) (String.length authority - colon - 1))
        in
        Ok { scheme; host; port })
;;

type error =
  | Grpc_status of Grpc_frame.Status.t
  | Transport of string
  | Protocol of string

let error_to_string = function
  | Grpc_status st -> Printf.sprintf "gRPC error %s" (Grpc_frame.Status.to_string st)
  | Transport msg -> Printf.sprintf "gRPC transport error: %s" msg
  | Protocol msg -> Printf.sprintf "gRPC protocol error: %s" msg
;;

type t =
  { endpoint : endpoint
  ; base_url : string
  ; base_headers : string list
  ; chunked_headers : string list
  ; ca_cert : string option
  }

let curl_initialized = ref false

let ensure_curl_init () =
  if not !curl_initialized
  then (
    Curl.global_init Curl.CURLINIT_GLOBALALL;
    Curl_lwt.setopt (Curl.Multi.CURLMOPT_PIPELINING [ Curl.Multi.PIPE_MULTIPLEX ]);
    curl_initialized := true)
;;

let format_base_url { scheme; host; port } =
  let http_scheme =
    match scheme with
    | `Grpc -> "http"
    | `Grpcs -> "https"
  in
  let formatted_host = if String.contains host ':' then "[" ^ host ^ "]" else host in
  Printf.sprintf "%s://%s:%d" http_scheme formatted_host port
;;

let create ~endpoint ~headers ~ca_cert =
  ensure_curl_init ();
  let extra_headers =
    List.map (fun (k, v) -> Printf.sprintf "%s: %s" (String.lowercase_ascii k) v) headers
  in
  (* Suppress Expect: 100-continue so large POSTs stream immediately. *)
  let common =
    [ "content-type: application/grpc"
    ; "te: trailers"
    ; "user-agent: dune-reapi/0.1"
    ; "expect:"
    ]
  in
  let base_headers = common @ extra_headers in
  (* Telling libcurl "transfer-encoding: chunked" enables streaming POST of
     unknown length; libcurl's HTTP/2 stack strips the header on the wire and
     streams HTTP/2 DATA frames until readfunction returns "". *)
  let chunked_headers = common @ ("transfer-encoding: chunked" :: extra_headers) in
  { endpoint
  ; base_url = format_base_url endpoint
  ; base_headers
  ; chunked_headers
  ; ca_cert
  }
;;

let close _t = Lwt.return_unit

let parse_header_line line =
  match String.index_opt line ':' with
  | None -> None
  | Some idx ->
    let k = String.lowercase_ascii (String.trim (String.sub line 0 idx)) in
    let v = String.trim (String.sub line (idx + 1) (String.length line - idx - 1)) in
    if String.length k = 0 then None else Some (k, v)
;;

let configure_handle t h ~path ~chunked ~errbuf =
  Curl.set_nosignal h true;
  Curl.set_connecttimeout h 30;
  Curl.set_tcpkeepalive h true;
  Curl.set_tcpkeepidle h 30;
  Curl.set_tcpkeepintvl h 10;
  Curl.set_errorbuffer h errbuf;
  Curl.set_url h (t.base_url ^ path);
  (match t.endpoint.scheme with
   | `Grpc -> Curl.set_httpversion h Curl.HTTP_VERSION_2_PRIOR_KNOWLEDGE
   | `Grpcs ->
     Curl.set_httpversion h Curl.HTTP_VERSION_2TLS;
     Option.iter (Curl.set_cainfo h) t.ca_cert);
  Curl.set_post h true;
  Curl.set_httpheader h (if chunked then t.chunked_headers else t.base_headers)
;;

let run_curl t ~path ~chunked ~configure_request ~on_message =
  let h = Curl.init () in
  let errbuf = ref "" in
  let grpc_status_raw = ref None in
  let grpc_message_raw = ref None in
  let decoder = Grpc_frame.Decoder.create () in
  let callback_err = ref None in
  Lwt.finalize
    (fun () ->
       configure_handle t h ~path ~chunked ~errbuf;
       Curl.set_headerfunction h (fun line ->
         try
           (match parse_header_line line with
            | Some ("grpc-status", v) -> grpc_status_raw := Some v
            | Some ("grpc-message", v) -> grpc_message_raw := Some v
            | _ -> ());
           String.length line
         with
         | exn ->
           if Option.is_none !callback_err
           then callback_err := Some (Printexc.to_string exn);
           0);
       Curl.set_writefunction h (fun chunk ->
         match !callback_err with
         | Some _ -> 0
         | None ->
           (try
              match Grpc_frame.Decoder.feed_iter decoder chunk ~f:on_message with
              | Ok () -> String.length chunk
              | Error msg ->
                callback_err := Some msg;
                0
            with
            | exn ->
              callback_err := Some (Printexc.to_string exn);
              0));
       configure_request h callback_err;
       let+ code = Curl_lwt.perform h in
       match !callback_err with
       | Some msg -> Error (Protocol msg)
       | None ->
         (match code with
          | Curl.CURLE_OK ->
            let http_status = Curl.get_responsecode h in
            if http_status <> 200
            then
              Error
                (Protocol
                   (Printf.sprintf "unexpected HTTP status %d for %s" http_status path))
            else (
              match !grpc_status_raw with
              | None -> Error (Protocol "missing grpc-status header/trailer")
              | Some raw ->
                let code =
                  match int_of_string_opt (String.trim raw) with
                  | Some n -> Grpc_frame.Status.code_of_int n
                  | None -> Unknown
                in
                let message =
                  match !grpc_message_raw with
                  | None -> ""
                  | Some m -> Grpc_frame.percent_decode m
                in
                let st = { Grpc_frame.Status.code; message } in
                if not (Grpc_frame.Status.is_ok st)
                then Error (Grpc_status st)
                else if Grpc_frame.Decoder.has_trailing_bytes decoder
                then Error (Protocol "truncated gRPC message frame")
                else Ok ())
          | err ->
            let detail = String.trim !errbuf in
            let msg =
              if String.length detail > 0
              then Printf.sprintf "%s (%s)" (Curl.strerror err) detail
              else Curl.strerror err
            in
            Error (Transport msg)))
    (fun () ->
       Curl.cleanup h;
       Lwt.return_unit)
;;

let configure_single_request request h _callback_err =
  let frame = Grpc_frame.encode request in
  Curl.set_postfieldsize h (String.length frame);
  Curl.set_postfields h frame
;;

let configure_streaming_request next_request h callback_err =
  let cur = ref "" in
  let cur_off = ref 0 in
  let eof = ref false in
  Curl.set_readfunction h (fun max_len ->
    try
      let rec fill () =
        let total = String.length !cur in
        let avail = total - !cur_off in
        if avail > 0
        then
          if !cur_off = 0 && avail <= max_len
          then (
            let out = !cur in
            cur := "";
            out)
          else (
            let n = min max_len avail in
            let out = String.sub !cur !cur_off n in
            cur_off := !cur_off + n;
            if !cur_off >= total
            then (
              cur := "";
              cur_off := 0);
            out)
        else if !eof
        then ""
        else (
          match next_request () with
          | None ->
            eof := true;
            ""
          | Some msg ->
            cur := Grpc_frame.encode msg;
            cur_off := 0;
            fill ())
      in
      fill ()
    with
    | exn ->
      if Option.is_none !callback_err then callback_err := Some (Printexc.to_string exn);
      eof := true;
      "")
;;

let run_single_response t ~kind ~path ~chunked ~configure_request =
  let response = ref None in
  let+ res =
    run_curl t ~path ~chunked ~configure_request ~on_message:(fun msg ->
      match !response with
      | None ->
        response := Some msg;
        Ok ()
      | Some _ ->
        Error (Printf.sprintf "multiple responses for %s gRPC call %s" kind path))
  in
  match res with
  | Error _ as e -> e
  | Ok () ->
    (match !response with
     | Some msg -> Ok msg
     | None ->
       Error (Protocol (Printf.sprintf "empty response for %s gRPC call %s" kind path)))
;;

let unary t ~path ~request =
  run_single_response
    t
    ~kind:"unary"
    ~path
    ~chunked:false
    ~configure_request:(configure_single_request request)
;;

let server_streaming t ~path ~request ~on_message =
  run_curl
    t
    ~path
    ~chunked:false
    ~configure_request:(configure_single_request request)
    ~on_message
;;

let client_streaming t ~path ~next_request =
  run_single_response
    t
    ~kind:"client-streaming"
    ~path
    ~chunked:true
    ~configure_request:(configure_streaming_request next_request)
;;
