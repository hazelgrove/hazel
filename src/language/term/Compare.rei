/* Whether two types are equal, or consistent. */

type judgment =
  | Equal
  | Consistent
  /* The first says all that the second does: they are consistent, and what they
     say together is the first. */
  | More_precise;

type answer =
  | Yes
  | No
  /* Neither: a definition that grows went on for too long (Compare.run). */
  | Stopped;

/* [casts]: while a program runs, for which every answer has to hold however its
   holes are filled. */
let types:
  (~casts: bool=?, judgment, Ctx.t, TermBase.Typ.t, TermBase.Typ.t) => answer;

/* The one form of the question whether two types are consistent: two have the
   same if they are the same but for how their variables are called. Those of
   this question, in one order. */
let question:
  (~casts: bool, Ctx.t, TermBase.Typ.t, TermBase.Typ.t) =>
  (string, list(Definition.needed));
