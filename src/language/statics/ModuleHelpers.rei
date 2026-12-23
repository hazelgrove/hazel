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

/* The names an item of a module exports: those it binds that no later item
   binds again. */
type exported =
  pri {
    values: list(Var.t),
    type_: option(Var.t),
  };
let exports_nothing: exported;
let exported_names: list(Mod.t) => Id.Map.t(exported);

/* What a name is to a module at one of its items: bound outside the module,
   the member of that label, which an earlier item exports, or bound in the
   body and no member. */
type standing =
  | Outside
  | Exported(string)
  | Local;

type binding = {
  name: TyVar.t,
  is_type: bool,
  standing,
};

/* What an item binds, given as the entries it adds to its context, newest
   first, and what each is to the module. [label] is the label of the member a
   name of the item's is (Mod.label). */
let bound_by:
  (~label: Var.t => Var.t, exported, list(Ctx.entry)) => list(binding);

/* What an item of a module asks of the items before it: what a name is to the
   module, and by which name one of them binds the member of a label. */
type siblings = {
  standing: TyVar.t => standing,
  member: (~is_type: bool, string) => option(TyVar.t),
};
let no_siblings: siblings;
let with_bound: (list(binding), siblings) => siblings;

/* [ty], the type of an item of a module's body, as the module's signature
   states it. [ctx] is in scope at the item, and [inner] is that and what the
   item binds. [standing] says what a name bound before the item is to the
   module. A mention of a member refers to it (Typ.to_member_refs); any other
   name the body binds is spelled out. */
let exported_type:
  (~inner: Ctx.t, ~ctx: Ctx.t, ~standing: TyVar.t => standing, Typ.t) => Typ.t;

/* What a signature expects of the members of a module checked against it. A
   type that it hides is the one that the module defines, so what is expected of
   an item depends on the items before it: [awaited] are such types that the
   members mention. */
type expected = {
  members: list(Sig.member),
  awaited: list(Typ.awaited),
};
let expects_nothing: expected;
/* What the signature that [ana] is expects, if it is one. */
let expected_of: (Ctx.t, Typ.t) => option(expected);
/* What is expected at the item where [ctx] is in scope, after [siblings], of the
   members that [select] gives for each. */
let expected_members:
  (
    ~ctx: Ctx.t,
    ~siblings: siblings,
    ~select: Sig.member => list(Sig.member),
    expected
  ) =>
  list(Sig.member);

/* The pattern type and the signature members it checks. */
type pat_expectation =
  pri {
    ty: Typ.t,
    names: list(Var.t),
  };
let expected_pat_type:
  (~ctx: Ctx.t, list(Sig.member), Pat.t) => option(pat_expectation);

/* The members, by their labels, that a pattern with this expectation is checked
   for on its item. One whose expected type awaits a type that no item before
   defines is not: that is unknown there. */
let checked_on_item:
  (
    ~ctx: Ctx.t,
    ~siblings: siblings,
    ~label: Var.t => string,
    expected,
    pat_expectation
  ) =>
  list(string);

/* Keep the last binding of each member name and kind. */
let exports: list(Sig.t) => list(Sig.t);
/* The exported items as read outside the module, once all are known: a type
   hidden by a module of the body that is no member is a member's, or unknown
   (Typ.own_hidden). [inner] is in scope at the end of the body. */
let own_hidden: (~inner: Ctx.t, ~outer: Ctx.t, list(Sig.t)) => list(Sig.t);
let missing_items: (~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
/* The items with the missing ones beside them, as the expected signature
   declares them; a missing hidden type may be anything. */
let with_missing:
  (~ctx: Ctx.t, ~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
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
