include (module type of StaticsBase);
let syn_marks_match:
  (~joining: Typ.joining=?, Ctx.t, list(Typ.t), list(Id.t)) =>
  (Typ.t, list(Mark.t));
let ctr_ana_typ: (Ctx.t, Typ.t, Constructor.t) => option(Typ.t);
/* Parameters and constructors of a sum declaration. [disputed] (default true):
   also those of a type member that is `?` for being declared in two ways. */
let constructors:
  (~disputed: bool=?, Ctx.t, Typ.t) =>
  option((list(list(TPat.t)), Typ.sum_map));
/* An exported constructor names its declaring type. The checked path
   supplies the family at the use, including any hidden siblings. */
type qualified = {
  family: Typ.t,
  schema: Typ.t,
};
type selection =
  | Field(Typ.t)
  | Variant(qualified)
  | NeedsPath
  | Missing;
type exports = {
  labels: list(string),
  constructors: list(string),
  with_payload: list(string),
  select: (~self: Typ.t=?, ~before_dot: bool, string) => selection,
};
let exports: (Ctx.t, TermBase.signature) => exports;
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
    ~qualified: qualified=?,
    Ctx.t,
    Constructor.t,
    Typ.t,
    option(option(Typ.t))
  ) =>
  resolved;
/* [ctor] applied to [args] as one type application (`C@<A>` or
   `C@<A, B>`); [rewrap] builds the outer node. */
let wrap_typ_param_aps:
  (~rewrap: Exp.term => Exp.t=?, Exp.t, list(Typ.t)) => Exp.t;
/* Whether a type is a `poly` as it stands, not under parentheses or by an
   alias. */
let is_poly: Typ.t => bool;
/* The type constructor [name] is declared with, a `poly`, where [ana] says
   none of its type arguments: [exp_typ] and [pat_typ] use it at unknown ones. */
let typ_if_unsaid: Info.t => option(Typ.t);
let takes_no_argument: Typ.t => bool;
let applied_marks:
  (~applied: bool, Constructor.t, Typ.t, list(Mark.t)) => list(Mark.t);
/* The type of constructor [name] where [ana] is expected, and its marks, in
   an expression and in a pattern: a polymorphic constructor's schema at the
   type arguments [ana] implies. The last argument is the type a prior
   elaboration recorded on the constructor, if any. What fits [ana] by these
   is what completion offers (TyDiCtx). */
let exp_typ:
  (~applied: bool=?, Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
let pat_typ:
  (
    ~is_ap_head: bool,
    ~qualified: qualified=?,
    Ctx.t,
    Constructor.t,
    Typ.t,
    option(option(Typ.t))
  ) =>
  (Typ.t, list(Mark.t));
