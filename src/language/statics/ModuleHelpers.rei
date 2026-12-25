/* Module exports and the expectations supplied by a closed signature. */

/* The type path that an expression is, if it is one: `M`, `M.P`. */
let path_of: (Ctx.t, Exp.t) => option(Typ.t);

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

/* [ty], the type of an item of a module's body, as the module's signature
   states it. [inner] is in scope at the item and [outer] at the module. A
   mention of a member an earlier item exports, given in [siblings] as the name
   it is bound as and its label, refers to the member (Typ.to_member_refs). Any
   other name the body binds is spelled out. */
let exported_type:
  (
    ~inner: Ctx.t,
    ~outer: Ctx.t,
    ~siblings: list((TyVar.t, Grammar.member_root)),
    Typ.t
  ) =>
  Typ.t;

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
/* A module may have more members than the signature it is checked against in two
   cases, and the others are then left out, values and types alike:

   - a module that is written out, as nothing else can use them. These are its
     items without them, the same list if there are none. */
let without_extra_members:
  (~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
/* - any module at which the signature is written: `(m : S)`, `let a : S = m`,
   `module M : S = m`. This is the type [ty] of the module without them, and
   without those of the modules in it, if it then fits the signature [ana].
   [~is_inside]: as a module in another is asked about, whose recursive type is
   not unfolded. */
let at_written_signature:
  (~is_inside: bool=?, Ctx.t, ~ana: Typ.t, Typ.t) => option(Typ.t);

/* An expression of type [ty] cast to [kept], which is [ty] without some members.
   The cast says nothing new of a member that stays as it is. One with a module in
   it has the type Unknown(SynSwitch) there, at which `seal` leaves it alone: at its
   own type a hole item would be gone, which that type does not tell of, and with it
   what the hole may still become. */
let leave_out: (Ctx.t, ~kept: Typ.t, Exp.t, Typ.t) => Exp.t;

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
