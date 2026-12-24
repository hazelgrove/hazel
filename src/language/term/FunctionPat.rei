/* The parts of the pattern in a function's shorthand definition,
   `let f(x)… : Ret = …`: the name (perhaps with a type), the parameters and
   the return type. None for any other pattern. [Equality] needs this too, so
   it is below [FunctionSugar], which gives the shorthand its meaning. */
let detect:
  TermBase.Pat.t =>
  option((TermBase.Pat.t, list(TermBase.Pat.t), option(TermBase.Typ.t)));

/* The variable that the pattern is, but for wrappers. */
let is_var: TermBase.Pat.t => option(Var.t);
/* How many functions the pattern can name so that they can call themselves
   and each other: one for a variable, several for a tuple of variables. None
   for any other pattern, whatever it binds. */
let get_num_of_vars: TermBase.Pat.t => option(int);
