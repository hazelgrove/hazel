/* Module exports and the expectations supplied by a closed signature. */

/* Checked value paths and the expression spelling of a call in a type. */
let path_of: (Ctx.t, StaticsBase.Map.t, Exp.t) => option(Typ.t);
let named_type: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let argument_type:
  (Ctx.t, StaticsBase.Map.t, Exp.t, ~ana: Typ.t, Typ.t) => option(Typ.t);
let as_expression:
  (Ctx.t, Typ.t) =>
  result((Exp.t, StaticsBase.Map.t => option(Typ.t)), Typ.t);

/* What the root of a type path, [x] in `x.T`, uses: the module it names, if it
   names one and not a type. */
let root_co_ctx: (Ctx.t, ~id: Id.t, TyVar.t) => CoCtx.t;

/* Each item alongside the bindings that it exports. A value has
   its bound name and its label, distinct after renaming. */
type exported =
  pri {
    values: list((Var.t, Var.t)),
    type_: option(Var.t),
  };
let exported_names: list(Mod.t) => list((Mod.t, exported));

/* Sig.find_value for many lookups at one signature. */
let value_lookup: (list(Sig.member), Var.t) => option(Typ.t);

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

let realized: (Ctx.t, list(Sig.t), ~by: list(Sig.member)) => list(Sig.t);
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
  (
    ~self: Typ.t=?,
    ~is_inside: bool=?,
    ~holes: Sig.holes=?,
    Ctx.t,
    ~ana: Typ.t,
    Typ.t
  ) =>
  Typ.t;
/* The same if it then fits the signature. */
let at_written_signature:
  (
    ~self: Typ.t=?,
    ~is_inside: bool=?,
    ~holes: Sig.holes=?,
    Ctx.t,
    ~ana: Typ.t,
    Typ.t
  ) =>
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
