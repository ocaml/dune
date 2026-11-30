open Stdune

let has_magic path =
  Io.with_file_in ~binary:true path ~f:(fun ic ->
    match really_input_string ic 4 with
    | exception End_of_file -> false
    | magic ->
      (* Magic values come from Apple's cctools:
         https://github.com/apple-oss-distributions/cctools/tree/cctools-1035.1.102
         include/mach-o/loader.h defines thin images and include/mach-o/fat.h
         defines universal images. Read the values as big-endian integers. *)
      (match String.get_int32_be magic 0 with
       | 0xfeedfacel
       | 0xcefaedfel
       | 0xfeedfacfl
       | 0xcffaedfel
       | 0xcafebabel
       | 0xbebafecal
       | 0xcafebabfl
       | 0xbfbafecal -> true
       | _ -> false))
;;
