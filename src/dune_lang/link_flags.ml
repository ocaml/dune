(* flags are duplicated because we want to have two sets of default (:standard)
   flags. [link_flags_cxx] will be used for executable with foreign_cxx when
   [use_standard_cxx_flags] is true *)
type 'a t =
  { link_flags : 'a
  ; link_flags_cxx : 'a
  }

module Spec = struct
  type t = Ordered_set_lang.Unexpanded.t

  let standard = Ordered_set_lang.Unexpanded.standard
  let decode ~check = Ordered_set_lang.Unexpanded.field "link_flags" ?check
  let equal = Ordered_set_lang.Unexpanded.equal
end

let get ~use_standard_cxx_flags (t : _ t) =
  if use_standard_cxx_flags then t.link_flags_cxx else t.link_flags
;;
