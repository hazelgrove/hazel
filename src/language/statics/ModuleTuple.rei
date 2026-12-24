/* Modules as the evaluator still takes them: labeled tuples.

   For this commit only: Statics gives a module a signature for its type and
   elaborates it to a module, and the evaluator has no modules yet. So the
   evaluator and the stepper read a module as the labeled tuple of its values,
   under a `let` for each of its items, and a signature as the type of that
   tuple, or as `?` where a hole stands for some of its members. */

/* The elaborated expression, so read. */
let of_exp: Exp.t => Exp.t;
