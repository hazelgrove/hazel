include (module type of StaticsBase);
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
/* A polymorphic declaration, the arguments the expected result gives
   it, and the resulting type. Without arguments this is the declaration. */
let expected_instance:
  (Ctx.t, Constructor.t, Typ.t) => option((Typ.t, list(Typ.t), Typ.t));
/* The declared type for a pattern on an unknown scrutinee. */
let pattern_schema: (Ctx.t, Constructor.t, Typ.t) => option(Typ.t);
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
