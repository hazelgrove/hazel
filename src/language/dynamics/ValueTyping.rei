/* The type of an evaluated term, read off what elaboration and evaluation
   left in it: literals, the types statics recorded on functions,
   constructors and ascriptions, and the types of builtins and operators.
   It does not re-run statics: a form whose type depends on bindings or on
   statics' context (a variable, a hole, a projection) is unknown.

   [ctx] is the scope of the program the term came from, for meeting its
   parts' types, which may name its aliases. */
let ty: (Ctx.t, DHExp.t) => Ty.t;
