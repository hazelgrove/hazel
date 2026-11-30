/* A term as it is written: an elaborated or evaluated term read back as the
   syntax that prints as it. Builtins read back as the variables naming
   them, a module's `let` as its `module` definition, a capitalized
   variable as the constructor it is written as, a negative literal as the
   negation of a literal, float negation as `0.0 -. e`, a function's type
   as an ascription on its pattern, statics' unknown types as holes, and
   the payloads statics fills in are dropped. None for a term with no
   syntax: a closure, a stepper residue or a dynamic error. */
let exp: TermBase.Exp.t => option(Grammar.Syntax.exp_t(IdTagged.IdTag.t));
