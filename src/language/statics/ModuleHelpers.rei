/* Module exports and the expectations supplied by a closed signature. */

/* The values a type, a pattern or a type's name uses where the context is
   in scope: the modules its type paths are rooted at (`M` in `M.T`), and
   what the expressions in it use. Read from the map statics has analyzed
   the term into. */
let typ_refs: (Ctx.t, StaticsBase.Map.t, Typ.t) => CoCtx.t;
let pat_refs: (Ctx.t, StaticsBase.Map.t, Pat.t) => CoCtx.t;
let tpat_refs: (Ctx.t, StaticsBase.Map.t, TPat.t) => CoCtx.t;

/* The same for the types and patterns written directly in an expression,
   not those in its subexpressions, a binding's pattern or a module's
   items. */
let exp_refs: (Ctx.t, StaticsBase.Map.t, Exp.t) => CoCtx.t;

let declared_type_names: list(Mod.t) => list(Var.t);
let type_declared_later: (Var.t, list(Mod.t)) => bool;
let expected_members:
  (~ctx: Ctx.t, ~declared: list(Var.t), list(Sig.t)) => list(Sig.member);

/* The pattern type and the signature members it checks. */
type pat_expectation =
  pri {
    ty: Typ.t,
    names: list(Var.t),
  };
let expected_pat_type:
  (~ctx: Ctx.t, list(Sig.member), Pat.t) => option(pat_expectation);

/* Keep the last binding of each member name and kind. */
let exports: list(Sig.t) => list(Sig.t);
let missing_items: (~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
/* The items of the list the analyzed signature declares. */
let declared_items: (~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
let extra_members: (~ana_items: list(Sig.t), list(Sig.t)) => list(Var.t);
let has_hole_binder: list(Mod.t) => bool;

/* Use the expected type for disagreements already reported on an item. */
let sealed:
  (
    ~ctx: Ctx.t,
    ~expected: list(Sig.member),
    ~checked: list(Var.t),
    ~mismatched_types: list(Var.t),
    list(Sig.t)
  ) =>
  list(Sig.t);
