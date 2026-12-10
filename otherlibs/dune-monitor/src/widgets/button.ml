open Import

let of_ ui f =
  let mouse_handler ~x:_ ~y:_ = function
    | `Left ->
      f ();
      `Handled
    | _ -> `Unhandled
  in
  Ui.mouse_area mouse_handler ui
;;
