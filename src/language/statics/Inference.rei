/* The type arguments that a program leaves out: `id(1)` for `id@<Int>(1)`.
   docs/type-inference.md says how a definition is solved, and Solver finds the
   types.

   A definition is walked by statics once. Where a polymorphic value stands and
   another type is expected ([instantiate]), its type arguments are unknowns in
   that walk, and what it finds is only kept if there were none. Else the solver
   is asked, and the definition is walked again with its answers, until every
   use has its arguments or is refused. So the last walk, the one that counts,
   is that of the program with the type arguments written out. */

/* A partial application must keep the constructor's own cast until
   its remaining arguments arrive (ascribe_constructor). */
type application =
  | Unapplied
  | TypeArgument(Typ.t)
  | Direct(Typ.t)
  | Deferred(Typ.t);

/* A walk over one definition. */
type t;

/* Where an expression stands: in the definition that is walked, or as one that
   is solved by itself, in the walk over what is around it, if there is one. */
type place =
  | Within(t)
  | Alone(option(t));

/* The [place] of what is solved by itself in this expression: the definition of
   a `let`, and the scope of the `let` where nothing around waits for its type. */
let definition: (t, Exp.t) => place;
let scope: (t, Exp.t) => place;

/* Discard the facts of a preliminary check when it is repeated. */
let checkpoint: (place, unit) => unit;

/* What a walk over an expression is given, but for the infos so far. */
type given = {
  term: Exp.t,
  ctx: Ctx.t,
  ana: Typ.t,
  only_type: bool,
  is_in_filter: bool,
  ap_head: application,
  ana_written: bool,
  settling: ModuleHelpers.settling,
  ancestors: Info.ancestors,
  scope: ImplicitQuantification.scope,
};

/* Walks a definition for as long as it takes, and adds the infos of the last walk.
   One in another that was walked with the same is not walked again. */
let solve:
  (
    ~around: option(t),
    given,
    StaticsBase.Map.t,
    (StaticsBase.Map.t, t) => (Info.exp, Exp.t, StaticsBase.Map.t)
  ) =>
  (Info.exp, Exp.t, StaticsBase.Map.t);

/* What to write for an argument that is not found, and why it is not. */
type instance =
  | At(list(list(Typ.t)))
  | NotFound(Mark.type_arguments);

/* Is this an instance even without an expectation? */
let nested_use: (t, Ctx.t, Exp.t, Typ.t) => bool;
/* The type arguments of [e], of type [syn], where [ana] is expected and [syn]
   alone does not fit, and the type at them; one list for each `poly`. None if
   [syn] is no `poly`, or needs a fitting expectation and has none. */
let instantiate:
  (t, Ctx.t, Exp.t, ~ana: Typ.t, ~syn: Typ.t) => option((instance, Typ.t));
/* A `poly` at such arguments. */
let at: (Ctx.t, Typ.t, list(list(Typ.t))) => Typ.t;
/* The elaboration of [user_term] at them. */
let apply: (~user_term: Exp.t, Exp.t, list(list(Typ.t))) => Exp.t;

/* What statics compares, for the solver: an expression of type [given] where
   [expected] is, and parts that are to have one type. */
let fits: (t, Ctx.t, Exp.t, ~expected: Typ.t, ~given: Typ.t) => unit;
/* A list disagreement survives :: and @, up to an ascription. */
let list_conflict: (t, Exp.t) => option(list(Typ.source));
let record_list:
  (t, Exp.t, option(Typ.t), ~conflict: Lazy.t(list(Typ.source))) => unit;
let meet_elements:
  (
    ~segment: bool,
    ~cons: bool,
    ~failed: bool,
    t,
    Ctx.t,
    StaticsBase.Map.t,
    (Info.exp, Typ.t),
    (Info.exp, Typ.t)
  ) =>
  option(Typ.t);

let meet_named:
  (~sites: list(Info.exp)=?, ~empty: Typ.t, Ctx.t, list(Typ.t)) =>
  option(Typ.t);
/* A join can ask for an instance even where the poly alone fits. */
let meet_all:
  (
    ~segment: bool=?,
    t,
    Ctx.t,
    StaticsBase.Map.t,
    ~empty: Typ.t,
    list(Info.exp),
    list(Typ.t)
  ) =>
  option(Typ.t);
/* None for a value that can stand on its own. Some(None) if the
   other side is still open and will say its type through the solver. */
let requested: (t, Exp.t) => option(option(Typ.t));

/* Whether a part of an expression can say something of an unknown, so that it
   is walked also where only the type of the whole is asked for. */
let is_needed: (t, Ctx.t, ~ana: Typ.t, Exp.t) => bool;
