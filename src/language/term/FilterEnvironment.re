/* Filter patterns retain the environment of their definition when the
   candidate path later crosses a closure with a different environment. */
type t = list((TermBase.filter, Environment.t(Exp.t)));
