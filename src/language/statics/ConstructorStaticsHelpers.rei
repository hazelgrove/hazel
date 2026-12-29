include (module type of StaticsBase);
let ctr_ana_typ: (Ctx.t, Typ.t, Constructor.t) => option(Typ.t);
/* Parameters and constructors of a sum declaration, with its own
   name still in scope at the binder [own], when given. */
let constructors:
  (~own: (Id.t, Typ.t)=?, Ctx.t, Typ.t) =>
  option((list(list(TPat.t)), Typ.sum_map));
/* The type and marks at one use, along with the type annotation and
   implicit arguments for elaboration. When a constructor is already
   annotated, that annotation selects its type. */
type resolved = {
  annotation: Typ.t,
  type_args: list(Typ.t),
  typ: Typ.t,
  marks: list(Mark.t),
};
let resolve:
  (
    ~allow_poly: bool=?,
    ~explicit: bool=?,
    Ctx.t,
    Constructor.t,
    Typ.t,
    option(option(Typ.t))
  ) =>
  resolved;
/* The arguments that a type has if it is this type constructor applied, through
   any aliases; of a function of so many [arrows], those of its result. */
let args_of_owner:
  (~arrows: int=?, Ctx.t, ~owner: TyVar.t, Typ.t) => option(list(Typ.t));
/* The open arguments of a name paired with those of the
   same name in the other type. */
let shared_arguments: (Ctx.t, Typ.t, Typ.t) => list((Typ.t, Typ.t));
/* Whether a type is a `poly` as it stands, not under parentheses or by an
   alias. */
let is_poly: Typ.t => bool;
/* The declaration for a constructor at entirely unknown arguments. */
let typ_if_unsaid: Info.t => option(Typ.t);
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
