/* The parts of the pattern in a function's shorthand definition,
   `let f(x)… : Ret = …`: the name (perhaps with a type), the parameters and
   the return type. None for any other pattern. [Equality] needs this too, so
   it is below [FunctionSugar], which gives the shorthand its meaning. */
let detect:
  TermBase.Pat.t =>
  option((TermBase.Pat.t, list(TermBase.Pat.t), option(TermBase.Typ.t)));
