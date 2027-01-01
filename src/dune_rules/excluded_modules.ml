open Import

type 'a t = (Loc.t * 'a) list ref

let create () = ref []
let add t ~loc name = t := (loc, name) :: !t

let check t ~excluded ~to_string =
  List.rev !t
  |> List.iter ~f:(fun (loc, name) ->
    if excluded name
    then
      User_error.raise
        ~loc
        [ Pp.textf "Module %s is excluded but it doesn't exist." (to_string name) ])
;;
