/* Finds the type arguments that a definition leaves out, from what the types
   around them say. It knows nothing of expressions: Inference walks those, and
   says which types had to agree.

   An unknown is `Unknown(Open(id, []))` in a type, and a part of one that
   statics took apart before it was known is `Open(id, path)`. Two types are
   compared by Typ.meet alone, so what an unknown is next to is what statics
   itself compares it with: names of types and modules, parameters that do not
   matter and recursive types are as they are there. */

/* An unknown, and where its use stands: what it is found to be has to mean
   something there. */
type unknown = {
  id: Id.t,
  ctx: Ctx.t,
};

/* The type of a tuple literal may still change when it is checked again.
   A list or a branch gives the meet of its parts, which may include one. */
type source =
  | Literal
  | Together
  | Value;

type fact =
  /* An expression of type [given] stands where [expected] is expected. */
  | Fits({
      ctx: Ctx.t,
      expected: Typ.t,
      given: Typ.t,
      source,
    })
  /* Of two parts written side by side, as the elements of a list. */
  | Alike(Ctx.t, Typ.t, Typ.t);

type answer =
  | Found(Typ.t)
  /* It depends on what is not known yet. */
  | Waits
  /* No evidence. A supplied ? is Found(?), even at settlement. */
  | Nothing(Id.t)
  /* At settlement the shape is known but contains free classes. */
  | Partial(Typ.t)
  /* Two arguments say otherwise. */
  | Clash(Typ.t, Typ.t)
  /* It would have itself in it. */
  | Endless
  /* It has a type variable in it that is not in scope at the use. */
  | OutOfScope(Typ.t);

/* In textual order, including repeats. Nothing carries the representative
   of the class, so equal arguments can be given a single binder. */
let replace_opens:
  ((Id.t, list(Grammar.type_part)) => option(Typ.t), Typ.t) => Typ.t;
let opens: Typ.t => list((Id.t, list(Grammar.type_part)));

/* What each unknown is, by the facts. The answers are in the order of the
   unknowns, and never depend on an id. On that order and on that of the facts
   depends which of two names of one type they have, and which two types a clash
   names, and which first; but not whether there is one.

   What is given counts first: `id(1)` is at Int also where a Bool is expected,
   which is then an error there, as with `id@<Int>(1)`. What is expected, or
   stands beside, says the rest, where it agrees. An expression of unknown type
   gives `?`; an expected `?` says nothing.

   A part of an unknown is that part of what the unknown is found to be. A use
   that is given one which is not known waits, whatever is expected of it.

   [settle]: nothing more will be known, so that what waits for a part is what it
   is without that. */
let solve: (~settle: bool, list(unknown), list(fact)) => list(answer);
