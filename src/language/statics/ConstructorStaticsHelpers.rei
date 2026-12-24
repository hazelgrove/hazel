include (module type of StaticsBase);
let syn_marks_match:
  (Ctx.t, list(Typ.t), list(Id.t)) => (Typ.t, list(Mark.t));
let ctr_ana_typ: (Ctx.t, Typ.t, Constructor.t) => option(Typ.t);
let syn_marks_ctr:
  (Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
/* The constructor entry named [name] that the expected type [ana]
   selects: the one [ana]'s sum declares (None if that declaration is not
   in ctx), or the innermost when [ana] does not declare [name]. */
let lookup_ctr_for_ana:
  (Ctx.t, Constructor.t, Typ.t) => option(Ctx.var_entry);
/* [ctor] applied to [args] as one type application (`C@<A>` or
   `C@<A, B>`); [rewrap] builds the outer node. */
let wrap_typ_param_aps:
  (~rewrap: Exp.term => Exp.t=?, Exp.t, list(Typ.t)) => Exp.t;
/* The implicit type arguments of a polymorphic constructor at [ana]:
   the owning alias's arguments when [ana] is that alias applied, else
   unknowns; [] for a monomorphic constructor. When [ana] is itself
   `poly`, also [] by default ([allow_poly] = true), so the constructor
   stays polymorphic; with [allow_poly] = false (patterns) it gets
   unknowns instead. */
let instantiation_args_for:
  (~allow_poly: bool=?, Ctx.t, Constructor.t, Typ.t) => list(Typ.t);
/* The type of constructor [name] where [ana] is expected, and its marks, in
   an expression and in a pattern: a polymorphic constructor's schema at the
   type arguments [ana] implies. The last argument is the type a prior
   elaboration recorded on the constructor, if any. What fits [ana] by these
   is what completion offers (TyDiCtx). */
let exp_typ:
  (Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
let pat_typ:
  (~is_ap_head: bool, Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
/* Whether the type an expression has by itself leaves type arguments of a
   constructor open, which only an expected type says: that of `S((1, true))`
   does, for `type O(t) = + N + S(t)`. */
type openness =
  | Settled
  /* It is such a constructor, or one applied to an argument: its own type says
     nothing of them. */
  | OpenConstructor
  /* One gives a part of its value: its own type may say something of others. */
  | OpenWithin;
let openness: (Ctx.t, Exp.t) => openness;
/* Whether it is not Settled */
let is_open: (Ctx.t, Exp.t) => bool;
/* What such a constructor is analyzed against, where `ana` is expected of it and
   what stands beside it is of type `beside`: both, if `beside` is of the
   constructor's own type. Any other expression is analyzed against `ana`. */
let ana_beside: (Ctx.t, Exp.t, Typ.t, ~beside: Typ.t) => Typ.t;
