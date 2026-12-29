/* Module exports and the expectations supplied by a closed signature. */

/* The variable that [e] is, if it can be the root of a path. */
let path_root: (Ctx.t, Exp.t) => option(Ctx.var_entry);

/* Extend [root] along dots checked as module selections. */
let path_of:
  (~root: Exp.t => option(Typ.t), StaticsBase.Map.t, Exp.t) => option(Typ.t);

/* What the root of a type path, [x] in `x.T`, uses: the module it names, if it
   names one and not a type. */
let root_co_ctx: (Ctx.t, ~id: Id.t, TyVar.t) => CoCtx.t;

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
    ~siblings: Ctx.TyVarMap.t(Grammar.member_root),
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

/* The first pass finds each checked member's own type, including those
   nested in it. A second pass to report errors may have a more precise
   signature from outside, so compare the type again there, without running
   another first pass at every level (see binding_item). */
type trial = {
  bindings: list((string, Typ.t)),
  fits: bool,
};
type settling =
  | Unsettled
  | Trying(ref(Id.Map.t(trial)))
  | Settled(Id.Map.t(trial));

let is_same_settling: (settling, settling) => bool;

let missing_items: (~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
/* A module may have more members than the signature it is checked against in two
   cases, and the others are then left out, values and types alike: one that is
   written out, as nothing else can use them, and any module at which the
   signature is written: `(m : S)`, `let a : S = m`, `module M : S = m`.

   The type [ty] of a module without the members that the signature [ana] does not
   list, and without those of the modules in it. One with a hole item that is left
   out, or that is written out with one ([~holes]), is assumed to have those
   that it lacks. [~is_inside]: as a module in another is asked about, whose
   recursive type is not unfolded. */
let narrowed:
  (~is_inside: bool=?, ~holes: Sig.holes=?, Ctx.t, ~ana: Typ.t, Typ.t) => Typ.t;
/* The same if it then fits the signature. */
let at_written_signature:
  (~is_inside: bool=?, ~holes: Sig.holes=?, Ctx.t, ~ana: Typ.t, Typ.t) =>
  option(Typ.t);

/* An expression of type [ty] cast to [kept], which is [ty] without some members.
   The cast says nothing new of a member that stays as it is. One with a module in
   it keeps its full type, but `seal` passes its value through unchanged.
   Casting it again could close a hole that its type does not mention. */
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

/* A disputed member as locally defined and as seen by later items.
   Map both out of a scope or through a container, and combine the
   disagreements from branches at the type of their common result. */
let disputed_type: (Ctx.t, ~declared: Typ.t, Typ.t) => Typ.t;
let supplied:
  (~at_binding: bool=?, Ctx.t, ~ana: Typ.t, Typ.t) => option((Typ.t, Typ.t));
let tuple_disputes:
  (
    list(TupleEntry.t(Typ.t)),
    list('v),
    ~of_entry: 'v => option((Typ.t, Typ.t))
  ) =>
  option((Typ.t, Typ.t));
let map_dispute:
  (option((Typ.t, Typ.t)), ~f: Typ.t => Typ.t) => option((Typ.t, Typ.t));
let join_disputes:
  (Ctx.t, list(option((Typ.t, Typ.t))), Typ.t) => option((Typ.t, Typ.t));
