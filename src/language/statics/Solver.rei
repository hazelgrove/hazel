/* A site can take several type arguments. Count binders from zero, across
   groups, in declaration order. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type place =
  | Parameter
  | Written
  | Expression
  | Element
  | Argument(int);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type reason =
  | Disagreement
  | Cycle
  | Escape
  | ComparisonLimit;

[@deriving (show({ with_path: false }), sexp, yojson)]
type answer = {
  site: Id.t,
  place,
  /* A shared Infer variable here denotes an unconstrained implicit part.
     The elaborator uses [runtime] to erase it. */
  ty: Typ.t,
  sources: lazy_t(list(Typ.source)),
  conflict: option(reason),
  /* Independent conflicts can have exponentially many combinations.
     They belong to a query at this site, never to checking the program. */
  choices: lazy_t(list(Typ.t)),
};

type root = {
  site: Id.t,
  place,
  ctx: Ctx.t,
  instances: bool,
};

type comparison = {
  /* The left side was supplied by the application rule. */
  for_call: bool,
  at: Id.t,
  ctx: Ctx.t,
  left: Typ.t,
  right: Typ.t,
};

let variable: Id.t => Typ.t;
let runtime: Typ.t => Typ.t;
/* A hidden solution is available to the inspector. It has no
   spelling at the site, so the inserted argument stays gradual. */
let hidden: answer => bool;
let argument: answer => Typ.t;
let align_literals:
  (
    ~joining: Typ.joining=?,
    Ctx.t,
    ~literal: 'a => bool,
    ~typ: 'a => Typ.t,
    list('a)
  ) =>
  option(list(Typ.t));
let solve:
  (
    ~at_binder: (Ctx.t, Typ.t) => Typ.t=?,
    ~literals: Id.Set.t=?,
    ~joined: Id.Map.t(Known.t)=?,
    ~continued: Ctx.TyVarMap.t(list(Thing.t))=?,
    ~selected: Id.Map.t(list(list(Grammar.type_part)))=?,
    Id.Map.t(root),
    list(comparison)
  ) =>
  Id.Map.t(answer);

let fill: (Ctx.t, Id.Map.t(answer), Typ.t) => Typ.t;
