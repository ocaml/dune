type t =
  { fd : Unix.file_descr
  ; mutable closed : bool
  }

let unsafe_file_descr_to_int (fd : Unix.file_descr) = (Obj.magic fd : int)
let unsafe_file_descr_of_int (fd : int) : Unix.file_descr = Obj.magic fd
let unsafe_to_int t = unsafe_file_descr_to_int t.fd
let equal_raw_fd = Poly.equal
let raw_fd_repr = Repr.view Repr.int ~to_:unsafe_file_descr_to_int
let unsafe_to_unix_file_descr t = t.fd
let unsafe_of_unix_file_descr fd = { fd; closed = false }
let is_closed t = t.closed
let unsafe_of_int fd = unsafe_of_unix_file_descr (unsafe_file_descr_of_int fd)

let dup t =
  assert (not t.closed);
  unsafe_of_unix_file_descr (Unix.dup t.fd)
;;

let set_close_on_exec t = Unix.set_close_on_exec t.fd
let clear_close_on_exec t = Unix.clear_close_on_exec t.fd

let set_nonblock t =
  assert (not t.closed);
  Unix.set_nonblock t.fd
;;

let to_in_channel t =
  if t.closed then Code_error.raise "Fd.to_in_channel: already closed" [];
  Unix.in_channel_of_descr t.fd
;;

let to_out_channel t =
  if t.closed then Code_error.raise "Fd.to_out_channel: already closed" [];
  Unix.out_channel_of_descr t.fd
;;

let close t =
  if not t.closed
  then (
    Unix.close t.fd;
    t.closed <- true)
;;

let repr =
  Repr.record
    "Fd.t"
    [ Repr.field "fd" raw_fd_repr ~get:(fun t -> t.fd)
    ; Repr.mutable_field "closed" Repr.bool ~get:(fun t -> t.closed)
    ]
;;

let equal t1 t2 = equal_raw_fd t1.fd t2.fd
let hash { fd; _ } = Poly.hash fd
let to_dyn = Repr.to_dyn repr
