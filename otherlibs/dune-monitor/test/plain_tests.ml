open Stdune
module Monitor_state = Dune_monitor.Monitor_state
module Plain = Dune_monitor.Plain
module Diagnostic = Dune_rpc.Private.Diagnostic

let make_diag id msg : Diagnostic.t =
  { targets = []
  ; id = Diagnostic.Id.create id
  ; message = Pp.verbatim msg
  ; loc = None
  ; severity = Some Error
  ; promotion = []
  ; directory = None
  ; related = []
  }
;;

let%expect_test
    "plain mode deduplicates status and handles diagnostics, refresh, and errors"
  =
  let state = Monitor_state.create () in
  let buf = Buffer.create 256 in
  let output = Format.formatter_of_buffer buf in
  let take () =
    Format.pp_print_flush output ();
    let s = Buffer.contents buf in
    Buffer.clear buf;
    s
  in
  let plain = Plain.create ~quiet:false ~output state in
  Monitor_state.set_connection state Connected;
  Monitor_state.set_progress state Waiting;
  Plain.print_status plain;
  Plain.print_status plain;
  Printf.printf "=== dedup status ===\n%s" (take ());
  let d1 = make_diag 1 "Error one" in
  let d2 = make_diag 2 "Error two" in
  ignore (Monitor_state.apply_diagnostics state [ Add d1; Add d2 ]);
  Monitor_state.set_progress state Failed;
  Plain.print_diagnostics plain [ d1; d2 ];
  Printf.printf "=== add diagnostics ===\n%s" (take ());
  ignore (Monitor_state.apply_diagnostics state [ Remove d1 ]);
  Plain.refresh plain;
  Printf.printf "=== refresh after remove ===\n%s" (take ());
  Plain.print_disconnected plain;
  Plain.print_status plain;
  Printf.printf "=== disconnected ===\n%s" (take ());
  Plain.print_error ~output "RPC server not running.";
  Printf.printf "=== error ===\n%s" (take ());
  [%expect
    {|
    === dedup status ===
    Initializing...
    === add diagnostics ===
    Error one
    Error two
    Had 2 errors, waiting for filesystem changes...
    === refresh after remove ===
    Error two
    Had 1 error, waiting for filesystem changes...
    === disconnected ===
    Error: Lost connection to server.
    Had 1 error, waiting for filesystem changes...
    === error ===
    Error: RPC server not running. |}]
;;

let%expect_test "plain quiet mode suppresses status lines but keeps diagnostics" =
  let state = Monitor_state.create () in
  let buf = Buffer.create 128 in
  let output = Format.formatter_of_buffer buf in
  let plain = Plain.create ~quiet:true ~output state in
  Monitor_state.set_connection state Connected;
  Monitor_state.set_progress state Success;
  Plain.print_status plain;
  let d1 = make_diag 1 "Quiet error" in
  ignore (Monitor_state.apply_diagnostics state [ Add d1 ]);
  Plain.print_diagnostics plain [ d1 ];
  Format.pp_print_flush output ();
  Printf.printf "%s" (Buffer.contents buf);
  [%expect {| Quiet error |}]
;;

let%expect_test "plain mode renders related diagnostic messages" =
  let state = Monitor_state.create () in
  let buf = Buffer.create 128 in
  let output = Format.formatter_of_buffer buf in
  let plain = Plain.create ~quiet:true ~output state in
  let pos = { Lexing.pos_fname = "foo.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 } in
  let loc : Lexbuf.Loc.t = { start = pos; stop = pos } in
  let diag : Diagnostic.t =
    { (make_diag 1 "Type mismatch") with
      related = [ { message = Pp.verbatim "Expected type int"; loc } ]
    }
  in
  Plain.print_diagnostics plain [ diag ];
  Format.pp_print_flush output ();
  Printf.printf "%s" (Buffer.contents buf);
  [%expect
    {|
    Type mismatch

    File "foo.ml", line 1, characters 0-0:
    Expected type int |}]
;;
