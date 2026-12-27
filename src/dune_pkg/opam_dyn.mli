val package_name : Dune_lang.Package_name.t -> Dyn.t
val package : Opam_package.t -> Dyn.t
val relop : Opam_formula.relop -> Dyn.t
val variable : Dune_lang.Package_variable_name.t -> Dyn.t
val filter : Opam_filter.t -> Dyn.t
val formula : ('a -> Dyn.t) -> 'a Opam_formula.formula -> Dyn.t
val filtered_formula : Opam_filter.filtered_formula -> Dyn.t
