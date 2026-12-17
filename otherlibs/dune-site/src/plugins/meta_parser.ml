include Dune_meta_parser.Meta_parser.Make (struct
    type lib_name = string

    let parse_lib_name _ n = n
    let error _ msg = invalid_arg msg
  end)
