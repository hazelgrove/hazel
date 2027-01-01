/* Whether two types are equal, or consistent. */

type judgment =
  | Equal
  | Consistent
  /* The first says all that the second does: they are consistent, and what they
     say together is the first. */
  | More_precise
  /* As More_precise, but can a meet reuse the first type as written?
     A type hole and the dynamic type make the same demands. Only the
     latter keeps the explicit answer when they meet. */
  | Keeps_meet;

/* RULE (the page, to use a `?`). Whether something was agreed on only because of a
   `?`, of a name that a hole of a signature stands for, or of any other hole: on
   one side or on both, as two can be filled differently. If not, there is no `?` in
   anything that was compared, and no hole that is filled changes the answer. */
type used_a_hole = Lazy.t(bool);

type answer =
  | Yes(used_a_hole)
  | No
  /* Neither: a definition that grows went on for too long (Compare.run). Of
     Typ.compare also: the two are consistent, but there is no room for their meet
     (Typ.meet_of). */
  | Stopped;

/* [casts]: while a program runs, for which every answer has to hold however its
   holes are filled. [branching]: where what its branches hide is put together, two of
   these agree as in [Thing.union]. Elsewhere two things agree by a gap, and that is a
   yes by a hole, if the question is whether they are consistent. */
let types:
  (
    ~casts: bool=?,
    ~branching: Id.t=?,
    judgment,
    Ctx.t,
    TermBase.Typ.t,
    TermBase.Typ.t
  ) =>
  answer;
/* Visit the inference variables encountered while comparing these types,
   including those in parts beside a mismatch. */
let evidence:
  (
    Ctx.t,
    TermBase.Typ.t,
    TermBase.Typ.t,
    ~on_limit: (~from_left: bool, Id.t, list(Grammar.type_part)) => unit,
    ~on_hole:
      (
        ~from_left: bool,
        Id.t,
        list(Grammar.type_part),
        Definition.scope,
        Definition.head,
        Definition.value
      ) =>
      unit
  ) =>
  unit;
/* The same for two paths: whether they are one thing, or by a hole can be. */
let paths:
  (~branching: Id.t=?, Ctx.t, TermBase.Typ.t, TermBase.Typ.t) => answer;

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
   that is expected of a module that is written out, with [holes] in it. The second
   is said of a thing that fits. */
let fits:
  (
    ~seal: bool,
    ~holes: Sig.holes,
    Ctx.t,
    Known.t,
    TermBase.Typ.t,
    TermBase.Typ.t
  ) =>
  (fit, used_a_hole);
