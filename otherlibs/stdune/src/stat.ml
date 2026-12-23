type t =
  { mtime : Time.t
  ; ctime : Time.t
  ; size : int
  ; perm : Unix.file_perm
  ; kind : Unix.file_kind
  ; dev : int
  ; ino : int
  }

let repr =
  Repr.record
    "stat"
    [ Repr.field "mtime" Time.repr ~get:(fun t -> t.mtime)
    ; Repr.field "ctime" Time.repr ~get:(fun t -> t.ctime)
    ; Repr.field "size" Repr.int ~get:(fun t -> t.size)
    ; Repr.field "perm" Repr.int ~get:(fun t -> t.perm)
    ; Repr.field "kind" File_kind.repr ~get:(fun t -> t.kind)
    ; Repr.field "dev" Repr.int ~get:(fun t -> t.dev)
    ; Repr.field "ino" Repr.int ~get:(fun t -> t.ino)
    ]
;;

include Repr.Poly (struct
    type nonrec t = t

    let repr = repr
  end)

external stat : string -> t = "dune_stat"
