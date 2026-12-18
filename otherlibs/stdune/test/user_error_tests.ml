open Stdune

let () = Printexc.record_backtrace false

let%expect_test "user errors are serializable" =
  let loc = Loc.none in
  let error = User_error.make ~loc [ Pp.text "testing" ] in
  let (_ : string) = Marshal.to_string error ~sharing:true in
  [%expect {||}]
;;

let print_dyn d = print_endline (Dyn.to_string d)

let%expect_test "User_message.Compound.to_dyn" =
  let main = User_message.make [ Pp.text "main" ] in
  let related = [ User_message.make [ Pp.text "related" ] ] in
  let compound = { User_message.Compound.main; related; severity = Error } in
  print_dyn (User_message.Compound.to_dyn compound);
  let msg = User_message.make ~compound:[ compound ] [ Pp.text "outer" ] in
  print_dyn (User_message.to_dyn msg);
  [%expect
    {|
    { main =
        { loc = None
        ; paragraphs = [ Text "main" ]
        ; hints = []
        ; compound = []
        ; context = None
        ; dir = None
        ; has_embedded_location = false
        ; needs_stack_trace = false
        ; promotion = None
        }
    ; related =
        [ { loc = None
          ; paragraphs = [ Text "related" ]
          ; hints = []
          ; compound = []
          ; context = None
          ; dir = None
          ; has_embedded_location = false
          ; needs_stack_trace = false
          ; promotion = None
          }
        ]
    ; severity = Error
    }
    { loc = None
    ; paragraphs = [ Text "outer" ]
    ; hints = []
    ; compound =
        [ { main =
              { loc = None
              ; paragraphs = [ Text "main" ]
              ; hints = []
              ; compound = []
              ; context = None
              ; dir = None
              ; has_embedded_location = false
              ; needs_stack_trace = false
              ; promotion = None
              }
          ; related =
              [ { loc = None
                ; paragraphs = [ Text "related" ]
                ; hints = []
                ; compound = []
                ; context = None
                ; dir = None
                ; has_embedded_location = false
                ; needs_stack_trace = false
                ; promotion = None
                }
              ]
          ; severity = Error
          }
        ]
    ; context = None
    ; dir = None
    ; has_embedded_location = false
    ; needs_stack_trace = false
    ; promotion = None
    }
    |}]
;;

let%expect_test "User_message.Style.compare" =
  let bold = User_message.Style.Ansi_styles [ `Bold ] in
  let dim = User_message.Style.Ansi_styles [ `Dim ] in
  print_endline (Ordering.to_string (User_message.Style.compare bold dim));
  print_endline (Ordering.to_string (User_message.Style.compare bold bold));
  [%expect
    {|
    <
    =
    |}]
;;

let%expect_test "User_message.compare" =
  let base = User_message.make [ Pp.text "msg" ] in
  let with_context = { base with context = Some "default" } in
  let with_dir = { base with dir = Some "src" } in
  let promotion =
    { User_message.Diff_annot.in_source = Path.Source.of_string "a"
    ; in_build = Path.Build.relative Path.Build.root "a"
    }
  in
  let with_promotion = { base with promotion = Some promotion } in
  let compound =
    [ { User_message.Compound.main = base; related = []; severity = Warning } ]
  in
  let with_compound = { base with compound } in
  let show label other =
    Printf.printf "%s: %s\n" label (Ordering.to_string (User_message.compare base other))
  in
  show "context" with_context;
  show "dir" with_dir;
  show "promotion" with_promotion;
  show "compound" with_compound;
  [%expect
    {|
    context: <
    dir: <
    promotion: <
    compound: <
    |}]
;;
