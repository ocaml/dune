open Stdune

let make_diag id msg : Dune_rpc.Private.Diagnostic.t =
  { targets = []
  ; id = Dune_rpc.Private.Diagnostic.Id.create id
  ; message = Pp.verbatim msg
  ; loc = None
  ; severity = Some Error
  ; promotion = []
  ; directory = None
  ; related = []
  }
;;

let make_job id pid desc : Dune_rpc.Private.Job.t =
  { id = Dune_rpc.Private.Job.Id.create id
  ; pid
  ; description = Pp.verbatim desc
  ; started_at = 10.0
  }
;;

let stabilize_ui renderer size root =
  let rec loop n =
    let ui = Lwd.quick_sample root in
    Nottui.Renderer.update renderer size ui;
    let img = Nottui.Renderer.image renderer in
    if Lwd.is_damaged root
    then if n >= 10 then failwith "stabilize_ui did not converge" else loop (n + 1)
    else img
  in
  loop 1
;;

let render_plain_rows ~size:(width, height) image =
  List.init height ~f:(fun row ->
    let buffer = Buffer.create (max 16 width) in
    Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
    Buffer.contents buffer)
;;

let print_image ~size image =
  List.iter (render_plain_rows ~size image) ~f:(printfn "|%s|")
;;

let atom s = Csexp.Atom s
let list xs = Csexp.List xs
let parse_trace_event sexp = Dune_monitor.Trace_event.of_sexp sexp |> Option.value_exn
