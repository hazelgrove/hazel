open Util;
open StaticsBase;

/* `let p = def`, analyzed before the scope it binds over: see
   [uexp_to_info_map]'s `let_binding`. */
type let_binding = {
  p: Pat.t,
  def: Info.exp,
  def_elab: Exp.t,
  ty_p: Typ.t,
  ctx_scope: Ctx.t,
  modules: Ctx.TyVarMap.t(Known.t),
  /* Names needed to bind the pattern at another type during a dispute. */
  declared: list(string),
  is_rec: bool,
  /* What the enclosing signature checked on this binding. */
  checked_at: option(Typ.t),
  /* The signature's expectations that apply only at the binders. */
  at_binder: list((string, Typ.t)),
  /* The type the pattern is ascribed, its open parts the definition's as it is
     written: one with an error has the type expected of it otherwise. */
  own_ty: Typ.t,
};

/* A binding completed once its scope is analyzed: see `let_finish`. */
type let_finished = {
  p_ana: Info.pat,
  p_elab: Pat.t,
  def_elab: Exp.t,
  marks: list(Mark.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

/* `type T = def`, analyzed before the scope it binds over: see
   [type_decl_to_info_map]. */
type type_declared = {
  /* The declaration, unless its head names no alias. */
  bound: option(TypeDecl.t),
  ctx_scope: Ctx.t, /* binds the alias and its constructors */
  def_info: Info.typ,
  co_ctx: CoCtx.t,
};

/* A partial application must keep the constructor's own cast until
   its remaining arguments arrive (ascribe_constructor). */
type application =
  | BeforeDot
  | Unapplied
  | TypeArgument(Typ.t)
  | Direct(Typ.t)
  | Deferred(Typ.t);

/* Inputs to the ordinary rules, after desugaring and signature lookup.
   The incoming scope and probes are checked separately. */
type binding = {
  p: Pat.t,
  user_pat: Pat.t,
  def: Exp.t,
  expectation: option(ModuleHelpers.pat_expectation),
  guide: option(Typ.t),
  at_binder: list((string, Typ.t)),
};
type statement = {
  term: Exp.t,
  result: bool,
  ana: Typ.t,
  guide: option(Typ.t),
  ap_head: application,
  chain: ImplicitQuantification.chain,
  own_tvars: list(ImplicitQuantification.variable),
};
type mode = {
  scope: ImplicitQuantification.scope,
  ana_written: bool,
  is_in_filter: bool,
};
/* Descend and finish a chain without consuming a frame per item. */
type walk('a) =
  | Done('a)
  | Next(unit => walk('a), 'a => 'a)
  | Bind(walk('b), 'b => walk('a)): walk('a);
type progress('a) =
  | Complete('a)
  | More(unit => progress('a));
let bind: (walk('a), 'a => walk('b)) => walk('b);
let begin_walk: walk('a) => progress('a);
let drain: progress('a) => 'a;
let run: walk('a) => 'a;
let after_step: (walk('a), 'a => 'a) => walk('a);

/* A fragment belongs to the binder, type declaration or statement at
   definition. None covers enclosing syntax, extra shard ids and the
   ordinary suffix after a changed scope. Remove every before first,
   then install every after. A site can move between fragments. */
type change = {
  definition: option(Id.t),
  before: Map.t,
  after: Map.t,
};
type cache;
type pass;
exception Overlap;
let empty: (~surrounding: Map.t=?, Id.Map.t(unit)) => cache;
let changes: (pass, cache, Map.t) => (cache, list(change));
let container: (~pass: pass, ~ctx: Ctx.t, Pat.t, let_binding) => let_binding;
let active: option(pass) => option(pass);
let start: (~previous: option(cache), ~probe_ids: Id.Map.t(unit)) => pass;
let finish: (~probe_ids: Id.Map.t(unit), pass, Map.t) => (Map.t, cache);

let prepare:
  (
    ~pass: pass,
    ~ctx: Ctx.t,
    ~mode: mode,
    ~ancestors: Info.ancestors,
    binding,
    Map.t,
    Map.t => (let_binding, Map.t),
    (let_binding, CoCtx.t, Map.t) => (let_finished, Map.t)
  ) =>
  (
    let_binding,
    Map.t,
    (let_binding, CoCtx.t, Map.t) => (let_finished, Map.t),
  );
let statement:
  (
    ~pass: pass,
    ~ctx: Ctx.t,
    ~mode: mode,
    ~ancestors: Info.ancestors,
    statement,
    Map.t,
    Map.t => (Info.exp, Exp.t, Map.t)
  ) =>
  (Info.exp, Exp.t, Map.t);
let declaration:
  (
    ~pass: pass,
    ~ctx: Ctx.t,
    ~mode: mode,
    ~ancestors: Info.ancestors,
    (TPat.t, Typ.t),
    Map.t,
    Map.t => (type_declared, Map.t)
  ) =>
  (type_declared, Map.t);
