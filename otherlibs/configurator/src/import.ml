let sprintf = Printf.sprintf
let eprintf = Printf.eprintf
let ( ^/ ) = Filename.concat

exception Fatal_error of string

let die fmt = Printf.ksprintf (fun s -> raise (Fatal_error s)) fmt
let warn fmt = Printf.ksprintf (fun msg -> prerr_endline ("Warning: " ^ msg)) fmt

module Result = Stdlib.Result

module Exn = struct
  let protect ~f ~finally = Fun.protect ~finally f

  include Printexc
end

module Option = struct
  let map t ~f = Option.map f t
  let some_if cond x = if cond then Some x else None
  let some = Option.some
  let iter t ~f = Option.iter f t

  module O = struct
    let ( >>= ) = Option.bind
    let ( >>| ) x f = map x ~f
  end
end

module List = ListLabels
module Array = ArrayLabels

module Bool = struct
  let of_string = bool_of_string_opt
end

module Map (S : Map.OrderedType) = struct
  module M = MoreLabels.Map.Make (S)
  include M

  let update t key ~f = M.update ~key ~f t
  let find m k = M.find_opt k m
  let set t k v = add ~key:k ~data:v t

  let of_list =
    let rec loop acc = function
      | [] -> Result.Ok acc
      | (k, v) :: l ->
        (match find acc k with
         | None -> loop (set acc k v) l
         | Some v_old -> Error (k, v_old, v))
    in
    fun l -> loop empty l
  ;;

  let of_list_exn l =
    match of_list l with
    | Ok s -> s
    | Error (_, _, _) -> failwith "Map.of_list_exn: duplicate key"
  ;;
end

module Int = struct
  let of_string = int_of_string_opt

  module Map = Map (Int)
end

module Bytes = BytesLabels

module String = struct
  include StringLabels
  module Map = Map (String)

  let take s i = sub s ~pos:0 ~len:(min i (String.length s))

  let drop s n =
    let len = length s in
    sub s ~pos:(min n len) ~len:(max (len - n) 0)
  ;;

  let index s i = String.index_opt s i

  let split_lines s =
    let rec loop ~last_is_cr ~acc i j =
      if j = length s
      then (
        let acc =
          if j = i || (j = i + 1 && last_is_cr)
          then acc
          else sub s ~pos:i ~len:(j - i) :: acc
        in
        List.rev acc)
      else (
        match s.[j] with
        | '\r' -> loop ~last_is_cr:true ~acc i (j + 1)
        | '\n' ->
          let line =
            let len = if last_is_cr then j - i - 1 else j - i in
            sub s ~pos:i ~len
          in
          loop ~acc:(line :: acc) (j + 1) (j + 1) ~last_is_cr:false
        | _ -> loop ~acc i (j + 1) ~last_is_cr:false)
    in
    loop ~acc:[] 0 0 ~last_is_cr:false
  ;;

  let is_empty = function
    | "" -> true
    | _ -> false
  ;;

  let extract_words s ~is_word_char =
    let rec skip_blanks i =
      if i = length s
      then []
      else if is_word_char s.[i]
      then parse_word i (i + 1)
      else skip_blanks (i + 1)
    and parse_word i j =
      if j = length s
      then [ sub s ~pos:i ~len:(j - i) ]
      else if is_word_char s.[j]
      then parse_word i (j + 1)
      else sub s ~pos:i ~len:(j - i) :: skip_blanks (j + 1)
    in
    skip_blanks 0
  ;;

  let extract_comma_space_separated_words s =
    extract_words s ~is_word_char:(function
      | ',' | ' ' | '\t' | '\n' -> false
      | _ -> true)
  ;;

  let extract_blank_separated_words s =
    extract_words s ~is_word_char:(function
      | ' ' | '\t' -> false
      | _ -> true)
  ;;

  let split s ~on = StringLabels.split_on_char ~sep:on s
end

module Io = struct
  let with_file_in fn ~f = In_channel.with_open_bin fn f
  let with_file_out fn ~f = Out_channel.with_open_bin fn f
  let write_file fn data = with_file_out fn ~f:(fun oc -> output_string oc data)

  let write_lines fn lines =
    with_file_out fn ~f:(fun oc ->
      List.iter
        ~f:(fun line ->
          output_string oc line;
          output_string oc "\n")
        lines)
  ;;

  let read_all = In_channel.input_all
  let read_file fn = with_file_in fn ~f:read_all

  let with_lexbuf_from_file fn ~f =
    with_file_in fn ~f:(fun ic ->
      let lb = Lexing.from_channel ic in
      lb.lex_curr_p <- { pos_fname = fn; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 };
      f lb)
  ;;
end

module Sexp = Csexp
