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
