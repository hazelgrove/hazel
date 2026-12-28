include (module type of StaticsBase);
let syn_marks_match:
  (Ctx.t, list(Typ.t), list(Id.t)) => (Typ.t, list(Mark.t));
let ctr_ana_typ:
  (~pattern: bool=?, Ctx.t, Typ.t, Constructor.t) => option(Typ.t);
let syn_marks_ctr:
  (~pattern: bool=?, Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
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
/* Whether a type is a `poly` as it stands, not under parentheses or by an
   alias. */
let is_poly: Typ.t => bool;
/* The implicit type arguments of a polymorphic constructor at [ana]:
   the owning alias's arguments when [ana] is that alias applied, else
   unknowns; [] for a monomorphic constructor. When [ana] is itself
   `poly`, also [] by default ([allow_poly] = true), so the constructor
   stays polymorphic; with [allow_poly] = false (patterns) it gets
   unknowns instead. */
let instantiation_args_for:
  (~allow_poly: bool=?, Ctx.t, Constructor.t, Typ.t) => list(Typ.t);
/* The type constructor [name] is declared with, a `poly`, where [ana] says
   none of its type arguments: [exp_typ] and [pat_typ] use it at unknown ones. */
let typ_if_unsaid: (Ctx.t, Constructor.t, Typ.t) => option(Typ.t);
/* The type of constructor [name] where [ana] is expected, and its marks, in
   an expression and in a pattern: a polymorphic constructor's schema at the
   type arguments [ana] implies. The last argument is the type a prior
   elaboration recorded on the constructor, if any. What fits [ana] by these
   is what completion offers (TyDiCtx). */
let exp_typ:
  (Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
/* The type exp_typ gives, where syn_marks_ctr has given [syn] already: finding
   that goes through the whole of a recorded type. */
let exp_typ_of_syn:
  (Ctx.t, Constructor.t, Typ.t, option(option(Typ.t)), ~syn: Typ.t) => Typ.t;
let pat_typ:
  (~is_ap_head: bool, Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));

let pattern_only: (Ctx.t, Constructor.t, Typ.t) => option(Mark.t);
