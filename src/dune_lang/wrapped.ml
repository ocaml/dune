open Import

type t =
  | Simple of bool
  | Yes_with_transition of string

let repr =
  Repr.variant
    "wrapped"
    [ Repr.case "Simple" Repr.bool ~proj:(function
        | Simple b -> Some b
        | Yes_with_transition _ -> None)
    ; Repr.case "Yes_with_transition" Repr.string ~proj:(function
        | Yes_with_transition s -> Some s
        | Simple _ -> None)
    ]
;;

include Repr.Poly (struct
    type nonrec t = t

    let repr = repr
  end)

let decode =
  let open Decoder in
  sum
    [ "true", return (Simple true)
    ; "false", return (Simple false)
    ; ( "transition"
      , Syntax.since Stanza.syntax (1, 2)
        >>> let+ x = string in
            Yes_with_transition x )
    ]
;;

let encode =
  let open Encoder in
  function
  | Simple b -> bool b
  | Yes_with_transition m -> pair string string ("transition", m)
;;

let to_bool = function
  | Simple b -> b
  | Yes_with_transition _ -> true
;;

let to_dyn =
  let open Dyn in
  function
  | Simple s -> variant "Simple" [ bool s ]
  | Yes_with_transition s -> variant "Yes_with_transition" [ string s ]
;;
