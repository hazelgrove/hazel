/* Module exports and the expectations supplied by a closed signature. */

let collect_module_refs_in_typ: (Ctx.t, Id.t, Typ.t) => CoCtx.t;
let collect_pat_type_refs: (Ctx.t, Pat.t) => CoCtx.t;
let declared_type_names: list(Mod.t) => list(Var.t);
let type_declared_later: (Var.t, list(Mod.t)) => bool;
let abstract_members: (~declared: list(Var.t), list(Sig.t)) => list(Var.t);
let expected_members:
  (~ctx: Ctx.t, ~declared: list(Var.t), list(Sig.t)) => list(Sig.member);
let expected_in_body: (Ctx.t, list(Sig.member)) => list(Sig.member);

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
let has_hole_binder: list(Mod.t) => bool;

/* Use the expected type for disagreements already reported on an item. */
let sealed:
  (
    ~ctx: Ctx.t,
    ~expected: list(Sig.member),
    ~abstract: list(Var.t),
    ~checked: list(Var.t),
    ~mismatched_types: list(Var.t),
    list(Sig.t)
  ) =>
  list(Sig.t);

/* The module path an expression denotes, if it is one: a module variable
   or a member of one. */
let path_of_exp: (Ctx.t, Exp.t) => option(Typ.t);
