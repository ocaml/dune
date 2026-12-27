val package_name : OpamPackage.Name.t -> Dyn.t
val package : OpamPackage.t -> Dyn.t
val relop : OpamFormula.relop -> Dyn.t
val variable : OpamVariable.t -> Dyn.t
val filter : OpamFilter.t -> Dyn.t
val formula : ('a -> Dyn.t) -> 'a OpamFormula.formula -> Dyn.t
val filtered_formula : OpamFilter.filtered_formula -> Dyn.t
