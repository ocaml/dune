module OS = struct
  (* CR-someday alizter: Include mingw32, mongw64, cygwin *)
  type t =
    | Darwin
    | Linux
    | Windows
    | FreeBSD
    | NetBSD
    | OpenBSD
    | DragonFly
    | Haiku
    | Other

  let repr =
    Repr.variant
      "platform"
      [ Repr.case0 "Darwin" ~test:(function
          | Darwin -> true
          | _ -> false)
      ; Repr.case0 "Linux" ~test:(function
          | Linux -> true
          | _ -> false)
      ; Repr.case0 "Windows" ~test:(function
          | Windows -> true
          | _ -> false)
      ; Repr.case0 "FreeBSD" ~test:(function
          | FreeBSD -> true
          | _ -> false)
      ; Repr.case0 "NetBSD" ~test:(function
          | NetBSD -> true
          | _ -> false)
      ; Repr.case0 "OpenBSD" ~test:(function
          | OpenBSD -> true
          | _ -> false)
      ; Repr.case0 "DragonFly" ~test:(function
          | DragonFly -> true
          | _ -> false)
      ; Repr.case0 "Haiku" ~test:(function
          | Haiku -> true
          | _ -> false)
      ; Repr.case0 "Other" ~test:(function
          | Other -> true
          | _ -> false)
      ]
  ;;

  include Repr.Poly (struct
      type nonrec t = t

      let repr = repr
    end)

  external os : unit -> t = "stdune_os" [@@noalloc]

  let to_dyn = Repr.to_dyn repr
  let value = os ()
end

let assert_os what =
  if not (OS.equal OS.value what)
  then Code_error.raise "unexpected os" [ ("os", OS.(to_dyn value)) ]
;;
