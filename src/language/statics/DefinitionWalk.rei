/* One editor keeps the result of its last complete walk. A pass may reuse
   a local analysis only for unchanged syntax and checking inputs, including
   the names it reads and its probes. Even then it returns infos in the new
   context and at the new location. A cache never owns an earlier pass. */
open StaticsBase;
type cache;
type pass;
let start: (~previous: option(cache), ~probe_ids: Id.Map.t(unit)) => pass;
let finish: (~probe_ids: Id.Map.t(unit), pass, Map.t) => (Map.t, cache);

/* `let p = def`, analyzed before the scope it binds over: see
   [uexp_to_info_map]'s `let_binding`. */
type let_binding = {
  p: Pat.t,
  def: Info.exp,
  def_elab: Exp.t,
  ty_p: Typ.t,
  ctx_scope: Ctx.t,
  is_rec: bool,
  /* Whether the definition was checked against what a signature around it
     expects. */
  is_checked: bool,
};

/* A binding completed once its scope is analyzed: see `let_finish`. */
type let_finished = {
  pattern_type: Typ.t,
  p_elab: Pat.t,
  def_elab: Exp.t,
  marks: list(Mark.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

/* `type T = def`, analyzed before the scope it binds over: see
   [type_decl_to_info_map]. */
type declaration = {
  /* The declaration, unless its head names no alias. */
  bound: option(TypeDecl.t),
  ctx_scope: Ctx.t, /* binds the alias and its constructors */
  def_info: Info.typ,
  co_ctx: CoCtx.t,
};

type source = {
  syntax: DefinitionInputs.syntax,
  user_pat: option(Pat.t),
  expectation: option(ModuleHelpers.pat_expectation),
  ana_written: bool,
  is_in_filter: bool,
};

/* Leave containers to their members. Never publish a type-only analysis. */
let has_items: Exp.t => bool;
let standalone: (~only_type: bool, option(pass), Exp.t) => option(pass);

/* Share an unchanged scope after rechecking a container and its exports. */
let container:
  (~pass: pass, ~ctx: Ctx.t, ~key: Id.t, let_binding) => let_binding;

/* A binding's definition is checked on descent. Its pattern is finished
   with the actual uses in its scope on return. Only the latter needs to
   run again if the uses alone changed. */
let prepare:
  (
    ~pass: pass,
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~key: Id.t,
    source,
    Map.t,
    Map.t => (let_binding, Map.t),
    (let_binding, CoCtx.t, Map.t) => (let_finished, Map.t)
  ) =>
  (let_binding, Map.t, (CoCtx.t, Map.t) => (let_finished, Map.t));
let declaration:
  (
    ~pass: pass,
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~key: Id.t,
    source,
    Map.t,
    Map.t => (declaration, Map.t)
  ) =>
  (declaration, Map.t);
let statement:
  (
    ~pass: pass,
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~key: Id.t,
    source,
    Map.t,
    Map.t => (Info.exp, Exp.t, Map.t)
  ) =>
  (Info.exp, Exp.t, Map.t);

let map_infos:
  (
    ~parents: Info.ancestors => option(Info.ancestors)=?,
    Ctx.t => option(Ctx.t),
    Map.t,
    Map.t
  ) =>
  option(Map.t);

/* Descend and finish a chain without consuming a frame per item. */
type walk('a) =
  | Done('a)
  | Next(unit => walk('a), 'a => 'a);
let run: walk('a) => 'a;
let after_step: (walk('a), 'a => 'a) => walk('a);
