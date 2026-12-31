/* A site can take several type arguments. Count binders from zero, across
   groups, in declaration order. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type place =
  | Written
  | Expression
  | Element
  | Argument(int);

[@deriving (show({ with_path: false }), sexp, yojson)]
type reason =
  | Disagreement
  | Cycle
  | Escape;

[@deriving (show({ with_path: false }), sexp, yojson)]
type answer = {
  site: Id.t,
  place,
  /* A shared Infer variable here denotes an unconstrained implicit part.
     The elaborator uses [runtime] to erase it. */
  ty: Typ.t,
  sources: list(Typ.source),
  conflict: option(reason),
  choices: list(Typ.t),
};

type root = {
  site: Id.t,
  place,
  ctx: Ctx.t,
  instances: bool,
};

type comparison = {
  at: Id.t,
  ctx: Ctx.t,
  left: Typ.t,
  right: Typ.t,
};

let variable: Id.t => Typ.t;
let runtime: Typ.t => Typ.t;
let solve: (Id.Map.t(root), list(comparison)) => Id.Map.t(answer);
