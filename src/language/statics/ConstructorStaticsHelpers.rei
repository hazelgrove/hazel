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
/* Whether a type is a `poly` as it stands, not under parentheses or by an
   alias. */
let is_poly: Typ.t => bool;
/* The arguments that a type has if it is this type constructor applied, through
   any aliases; of a function of so many [arrows], those of its result. */
let args_of_owner:
  (~arrows: int=?, Ctx.t, ~owner: TyVar.t, Typ.t) => option(list(Typ.t));
/* The arguments of an open application paired with those of the
   same name in the other type. */
let shared_arguments: (Ctx.t, Typ.t, Typ.t) => list((Typ.t, Typ.t));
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
