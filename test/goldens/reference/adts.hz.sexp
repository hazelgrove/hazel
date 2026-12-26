(( "Error in term:\
  \n  Approved\
  \nNature of error: Redundant"
   "Error in term:\
  \n  Declined\
  \nNature of error: Expecting type ? -> ? but got inconsistent type Response'"
   "Error in term:\
  \n  Result\
  \nNature of error: Expected a type, but found a type function of kind (Type, Type) -> Type; apply it to type arguments, e.g. T(Int, Int)"
   "Error in term:\
  \n  case r\
  \n| Approved => false\
  \n| Declined(_) => true\
  \n| Approved => false\
  \nend\
  \nNature of error: Match is not exhaustive"
   "Error in term:\
  \n  f(a)\
  \nNature of error: Only type functions take type arguments")
 (Pass Pass Pass Pass Pass Pass Pass Pass) ())
