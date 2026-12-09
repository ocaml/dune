open Stdune

type byte_order =
  | Big
  | Little

(* Magic values and layouts come from Apple's cctools:
   https://github.com/apple-oss-distributions/cctools/tree/cctools-1035.1.102
   include/mach-o/loader.h defines mach_header (28 bytes) and
   mach_header_64 (32 bytes); include/mach-o/fat.h defines fat_header
   (8 bytes), fat_arch (20 bytes), and fat_arch_64 (32 bytes).
   Magic values below are read as big-endian integers. *)
module Magic = struct
  type t =
    | Thin of byte_order * int
    | Fat of byte_order * int

  let decode = function
    | 0xfeedfacel -> Some (Thin (Big, 28))
    | 0xcefaedfel -> Some (Thin (Little, 28))
    | 0xfeedfacfl -> Some (Thin (Big, 32))
    | 0xcffaedfel -> Some (Thin (Little, 32))
    | 0xcafebabel -> Some (Fat (Big, 20))
    | 0xbebafecal -> Some (Fat (Little, 20))
    | 0xcafebabfl -> Some (Fat (Big, 32))
    | 0xbfbafecal -> Some (Fat (Little, 32))
    | _ -> None
  ;;
end

let int32 byte_order bytes pos =
  match byte_order with
  | Big -> String.get_int32_be bytes pos
  | Little -> String.get_int32_le bytes pos
;;

let uint32 byte_order bytes pos =
  Int64.logand (Int64.of_int32 (int32 byte_order bytes pos)) 0xffff_ffffL
;;

let int64 byte_order bytes pos =
  match byte_order with
  | Big -> String.get_int64_be bytes pos
  | Little -> String.get_int64_le bytes pos
;;

let requires_signature =
  let invalid path message =
    User_error.raise
      [ Pp.textf "Invalid Mach-O file %s: %s" (Path.to_string path) message ]
  in
  let check_range path ~length ~offset ~size =
    if
      Int64.compare offset 0L < 0
      || Int64.compare size 0L < 0
      || Int64.compare offset length > 0
      || Int64.compare size (Int64.sub length offset) > 0
    then invalid path "truncated header or invalid offset"
  in
  let read path ic ~length offset size =
    check_range path ~length ~offset ~size:(Int64.of_int size);
    Stdlib.LargeFile.seek_in ic offset;
    match really_input_string ic size with
    | bytes -> bytes
    | exception End_of_file -> invalid path "truncated header"
  in
  let thin_requires_signature byte_order header =
    (* In both mach_header layouts, filetype is the fourth 32-bit field.
       The predicate follows sigtool's MachO::requiresSignature:
       https://github.com/nix-community/sigtool/blob/v0.2.3/macho.cpp#L237
       MH_EXECUTE, MH_PRELOAD, MH_DYLIB, MH_DYLINKER, MH_BUNDLE and
       MH_KEXT_BUNDLE. *)
    match int32 byte_order header 12 with
    | 0x2l | 0x5l | 0x6l | 0x7l | 0x8l | 0xbl -> true
    | _ -> false
  in
  fun path ->
    Io.with_file_in ~binary:true path ~f:(fun ic ->
      let magic =
        match really_input_string ic 4 with
        | bytes -> Magic.decode (String.get_int32_be bytes 0)
        | exception End_of_file -> None
      in
      match magic with
      | None -> false
      | Some magic ->
        let length = Stdlib.LargeFile.in_channel_length ic in
        (match magic with
         | Thin (byte_order, header_size) ->
           thin_requires_signature byte_order (read path ic ~length 0L header_size)
         | Fat (byte_order, arch_size) ->
           (* fat_header.nfat_arch is at byte 4; entries follow the 8-byte header.
             Both fat_arch layouts have their offset field at byte 8.
             As in sigtool's Commands::checkRequiresSignature, any slice can
             require signing:
             https://github.com/nix-community/sigtool/blob/v0.2.3/commands.cpp
          *)
           let count = uint32 byte_order (read path ic ~length 0L 8) 4 in
           let arch_size64 = Int64.of_int arch_size in
           let table_size = Int64.mul count arch_size64 in
           check_range path ~length ~offset:8L ~size:table_size;
           if Int64.equal count 0L then invalid path "empty architecture table";
           let rec loop remaining entry_offset =
             if Int64.equal remaining 0L
             then false
             else (
               let entry = read path ic ~length entry_offset arch_size in
               let offset =
                 match arch_size with
                 | 20 -> uint32 byte_order entry 8
                 | _ -> int64 byte_order entry 8
               in
               let magic = read path ic ~length offset 4 in
               let requires_signature =
                 match Magic.decode (int32 Big magic 0) with
                 | Some (Thin (byte_order, header_size)) ->
                   thin_requires_signature
                     byte_order
                     (read path ic ~length offset header_size)
                 | _ ->
                   (* cctools' misc/lipo.c accepts archive slices in universal
                     static libraries, identified by <ar.h>'s ARMAG (8 bytes,
                     including the newline). *)
                   if
                     String.equal magic "!<ar"
                     && String.equal (read path ic ~length offset 8) "!<arch>\n"
                   then false
                   else invalid path "invalid Mach-O slice"
               in
               requires_signature
               || loop (Int64.pred remaining) (Int64.add entry_offset arch_size64))
           in
           loop count 8L))
;;
