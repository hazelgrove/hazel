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

/* How a thing fits a type (the page, §5). */
type fit =
  /* Their types are consistent. */
  | As_it_is
  /* Two tuples, entry by entry. */
  | Entries(list(fit))
  /* Two signatures: each value that both have, and whether all else fits, the
     types in them and what only one of them has. */
  | Members({
      values: list((string, fit)),
      others_fit: bool,
    })
  | Misfit
  /* Nothing was found that does not fit, up to the limit. */
  | Undecided;
let does_fit: fit => bool;

/* Whether a thing of the first type, of which this is known, fits the second: as an
   argument, or with [seal] where the second is the type that is written at it, or
   that is expected of a module that is written out, with [holes] in it. */
let fits:
  (
    ~seal: bool,
    ~holes: Sig.holes,
    Ctx.t,
    Known.t,
    TermBase.Typ.t,
    TermBase.Typ.t
  ) =>
  fit;
