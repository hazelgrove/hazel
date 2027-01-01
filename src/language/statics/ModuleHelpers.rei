/* Module exports and the expectations supplied by a closed signature. */

type path_expression = {
  ctx: Ctx.t,
  exp: Exp.t,
  /* The parts that are no path. In [exp] a hole stands for each, so they are
     still to be checked. */
  no_paths: list(Typ.t),
  /* The parts that no stable path has, once [exp] is checked: a dot that takes no
     member of a module, and a view that hides members. */
  unstable: StaticsBase.Map.t => list(Typ.t),
};
/* An error if the whole of it is no path. */
let as_expression: (Ctx.t, Typ.t) => result(path_expression, Typ.t);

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

/* The pattern type and the signature members it checks. */
type pat_expectation =
  pri {
    ty: Typ.t,
    names: list(Var.t),
  };
/* The names of a pattern that have a type written on them. */
let annotated_names: Pat.t => list(Var.t);
let expected_pat_type:
  (~ctx: Ctx.t, list(Sig.member), Pat.t) => option(pat_expectation);

let missing_items: (~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
/* How an expression of type [ty], of which this is [known], fits [ana] (Compare.fits).

   A module may have more members than the signature it is checked against in two
   cases ([seal]), and the others are then left out, values and types alike: one
   that is written out, as nothing else can use them, and any module at which the
   signature is written: `(m : S)`, `let a : S = m`, `module M : S = m`. One with a
   hole item that is left out, or that is written out with one ([holes]), is
   assumed to have those that it lacks. */
let fits:
  (
    ~seal: bool,
    ~holes: Sig.holes=?,
    Ctx.t,
    ~known: Known.t=?,
    ~ana: Typ.t,
    Typ.t
  ) =>
  Compare.fit;
/* What [ty] is as one of [ana], which it fits like that: the signature, where it has
   to be read by its parts, with what the module has for each `?` in it.
   [keep_definitions]: and for each type that it hides. [self]: the module. */
let at_expected:
  (
    ~keep_definitions: bool,
    ~self: Typ.t=?,
    Ctx.t,
    Compare.fit,
    ~ana: Typ.t,
    Typ.t
  ) =>
  Typ.t;
/* What a message shows of one that does not fit: its hidden types by the path
   [self] where the signature says what they are, and with [seal] not the members
   that the signature does not list, as it is not because of these. */
let at_odds:
  (~seal: bool, ~self: Typ.t=?, Ctx.t, Compare.fit, ~ana: Typ.t, Typ.t) =>
  Typ.t;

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
