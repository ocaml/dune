open Stdune

type t =
  { mutable bytes : Bytes.t (* underlying bytes *)
  ; (* the position we can start reading from (until [pos_w]) *)
    mutable pos_r : int
  ; (* the position we can start writing to (until [Bytes.length bytes - 1]) *)
    mutable pos_w : int
  }

(* We can't use [Out_channel] for writes on Linux because we want to disable
   sigpipes. Eventually we'll move to event based IO and ditch the threads,
   so we'll need this anyway *)

let check_non_negative ~op ~name n =
  if n < 0
  then
    Code_error.raise
      (Printf.sprintf "Io_buffer.%s: negative %s" op name)
      [ name, Dyn.int n ]
;;

let create ~size =
  check_non_negative ~op:"create" ~name:"size" size;
  { bytes = Bytes.create size; pos_r = 0; pos_w = 0 }
;;

let length t = t.pos_w - t.pos_r
let max_buffer_size = 65536

let maybe_resize_to_fit t write_size =
  check_non_negative ~op:"maybe_resize_to_fit" ~name:"write_size" write_size;
  let buf_len = Bytes.length t.bytes in
  let capacity = buf_len - t.pos_w in
  if capacity < write_size
  then (
    let len = length t in
    let free_space = capacity + t.pos_r in
    let bytes =
      if free_space >= write_size
      then t.bytes
      else (
        let new_size =
          let needed = buf_len + max 0 (write_size - free_space) in
          max (min max_buffer_size (buf_len * 2)) needed
        in
        Bytes.create new_size)
    in
    Bytes.blit ~src:t.bytes ~src_pos:t.pos_r ~dst:bytes ~dst_pos:0 ~len;
    t.bytes <- bytes;
    t.pos_w <- len;
    t.pos_r <- 0)
;;

let read t len =
  check_non_negative ~op:"read" ~name:"len" len;
  let pos_r = t.pos_r + len in
  if pos_r > t.pos_w
  then
    Code_error.raise
      "not enough bytes in buffer"
      [ "len", Dyn.int len; "length", Dyn.int (length t) ];
  if pos_r = t.pos_w
  then (
    t.pos_r <- 0;
    t.pos_w <- 0)
  else t.pos_r <- pos_r
;;

let rec nat_digits digits x = if x < 10 then digits else nat_digits (digits + 1) (x / 10)

let rec fill_nat bytes pos i x =
  Bytes.set bytes i (Char.chr (Char.code '0' + (x mod 10)));
  if i > pos then fill_nat bytes pos (i - 1) (x / 10)
;;

let write_nat_into bytes pos n =
  if n < 10
  then (
    Bytes.set bytes pos (Char.chr (Char.code '0' + n));
    pos + 1)
  else (
    let end_pos = pos + nat_digits 1 n in
    fill_nat bytes pos (end_pos - 1) n;
    end_pos)
;;

let write_csexps =
  let rec loop bytes pos (csexp : Csexp.t) =
    match csexp with
    | Atom str ->
      let len = String.length str in
      let pos = write_nat_into bytes pos len in
      Bytes.set bytes pos ':';
      let pos = pos + 1 in
      Bytes.blit_string ~src:str ~src_pos:0 ~dst:bytes ~dst_pos:pos ~len;
      pos + len
    | List e ->
      Bytes.set bytes pos '(';
      let pos = loop_list bytes (pos + 1) e in
      Bytes.set bytes pos ')';
      pos + 1
  and loop_list bytes pos = function
    | [] -> pos
    | csexp :: rest -> loop_list bytes (loop bytes pos csexp) rest
  in
  fun t csexps ->
    let length =
      List.fold_left csexps ~init:0 ~f:(fun acc csexp ->
        acc + Csexp.serialised_length csexp)
    in
    maybe_resize_to_fit t length;
    t.pos_w <- loop_list t.bytes t.pos_w csexps
;;

let pos t = t.pos_r
let bytes t = t.bytes

let to_dyn ({ bytes; pos_r; pos_w } as t) =
  let open Dyn in
  record
    [ "contents", string (Bytes.sub_string bytes ~pos:pos_r ~len:(length t))
    ; "pos_w", int pos_w
    ; "pos_r", int pos_r
    ]
;;

let write_pos t = t.pos_w
let max_write_len t = Bytes.length t.bytes - t.pos_w

let commit_write t ~len =
  check_non_negative ~op:"commit_write" ~name:"len" len;
  let pos_w = t.pos_w + len in
  if pos_w > Bytes.length t.bytes
  then
    Code_error.raise
      "not enough space to commit write"
      [ "len", Dyn.int len; "t", to_dyn t ];
  t.pos_w <- pos_w
;;

let read_char_exn t =
  if t.pos_r >= t.pos_w
  then Code_error.raise "Io_buffer.read_char_exn: buffer is empty" [];
  let c = Bytes.get t.bytes t.pos_r in
  read t 1;
  c
;;

let read_into_buffer t buf ~max_len =
  check_non_negative ~op:"read_into_buffer" ~name:"max_len" max_len;
  let len = min max_len (t.pos_w - t.pos_r) in
  Buffer.add_subbytes buf t.bytes t.pos_r len;
  read t len;
  len
;;
