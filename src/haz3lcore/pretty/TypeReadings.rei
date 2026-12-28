/* The types of an expression or pattern that the cursor inspector compares.
   A projector can show one at a time. The names in each are read among all
   of them, including the type that labels lift the value to. */
open Language;

/* A constructor can be read at its declared type, which quantifies the
   type parameters of the sum. */
type own = {
  typ: Typ.t,
  of_constructor: bool,
};

type types =
  | Self(own)
  | Expected(Typ.t)
  | Equal(Typ.t)
  | Consistent(own, Typ.t)
  | Inconsistent(Typ.t, Typ.t);

type t = {
  ctx: Ctx.t,
  types,
  mark: option(Mark.t),
  suggestion: option(list(Message.part)),
  lifted_ty: option(Typ.t),
  introduced_labels: list(LabeledTuple.label),
  reordered: bool,
};

/* The problems sidebar supplies a subject for the suggestion. The bar
   and the projector are already next to the term. */
let exp: (~with_subject: bool=?, Info.exp) => t;
let pat: Info.pat => t;
let together: t => option(list(Typ.t));
