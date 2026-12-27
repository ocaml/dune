val package_name : Dune_lang.Package_name.t -> Dyn.t
val package : OpamPackage.t -> Dyn.t
val relop : OpamFormula.relop -> Dyn.t
val variable : Dune_lang.Package_variable_name.t -> Dyn.t
val filter : OpamFilter.t -> Dyn.t
val formula : ('a -> Dyn.t) -> 'a OpamFormula.formula -> Dyn.t
val filtered_formula : OpamFilter.filtered_formula -> Dyn.t
