include (module type of StaticsBase);
let syn_marks_match:
  (Ctx.t, list(Typ.t), list(Id.t)) => (Typ.t, list(Mark.t));
/* The type constructor [ctr] has in the sum that the expected type denotes or,
   if that is a function type, returns once it has all its arguments: an arrow
   if [ctr] takes an argument, else the sum. None if there is no such sum, or it
   does not declare [ctr]. */
let ctr_ana_typ: (Ctx.t, Typ.t, Constructor.t) => option(Typ.t);
/* The type expected of constructor [name] where it is applied and the
   application is expected to have type [ana]: its own type in [ana]'s sum, or
   else any arrow. Where that sum has it without an argument, an arrow to [ana],
   so that it is found there, and the application is not wrong as well. */
let ap_head_ana: (Ctx.t, Constructor.t, Typ.t) => Typ.t;
/* The mark for constructor [name], of type [ty], where it is applied to an
   argument, all of it or a part, that it does not take. */
let extra_arg_marks:
  (~is_applied: bool, Constructor.t, Typ.t) => list(Mark.t);
/* Whether the elaborated head of an application is a constructor that takes no
   argument, and so has that mark. */
let is_extra_arg_head: Exp.t => bool;
let syn_marks_ctr:
  (~is_applied: bool, Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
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
  (~is_applied: bool, Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
let pat_typ:
  (~is_ap_head: bool, Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
