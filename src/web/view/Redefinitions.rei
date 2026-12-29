/* A theorem exercise is one program: the prelude, the learner's lemmas and the
   goal. If a lemma cell defines a name of the prelude again, the goal means
   something else.

   Says so, for the program of the prelude and one that goes on from it, with
   the statics of the second. None if every name of the first still means the
   same at the end of the second. Local names and those of theorems do not
   count. */
type part =
  | Text(string)
  /* A name, or `use` */
  | Code(string);
let message:
  (
    ~prelude: Language.Exp.t,
    ~scratch: Language.Exp.t,
    Language.Statics.Map.t
  ) =>
  option(list(part));
/* The same as text, code in backticks */
let to_string: list(part) => string;
