(** Minimal HTTP/2 gRPC client over [curl] / [curl_lwt]. *)

type endpoint =
  { scheme : [ `Grpc | `Grpcs ]
  ; host : string
  ; port : int
  }

val parse_endpoint : string -> (endpoint, string) result

type error =
  | Grpc_status of Grpc_frame.Status.t
  | Transport of string
  | Protocol of string

val error_to_string : error -> string

type t

val create
  :  endpoint:endpoint
  -> headers:(string * string) list
  -> ca_cert:string option
  -> t

val close : t -> unit Lwt.t
val unary : t -> path:string -> request:string -> (string, error) result Lwt.t

val server_streaming
  :  t
  -> path:string
  -> request:string
  -> on_message:(string -> (unit, string) result)
  -> (unit, error) result Lwt.t

val client_streaming
  :  t
  -> path:string
  -> next_request:(unit -> string option)
  -> (string, error) result Lwt.t
