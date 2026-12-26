/* Module exports and the expectations supplied by a closed signature. */

let hides: (Ctx.t, Typ.t) => bool;
let as_expression: (Ctx.t, Typ.t) => result(Exp.t, Mark.path_error);

/* Read names, projections and calls from the checked expression. [root]
   may supply a name for a block result when recording aliases. */
let path_of:
  (~root: Exp.t => option(Typ.t)=?, Ctx.t, StaticsBase.Map.t, Exp.t) =>
  option(Typ.t);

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
   other name the body binds is spelled out. [on_local] records each such
   expansion. [on_hidden] reports a path whose owner would escape. */
let exported_type:
  (
    ~on_local: TyVar.t => unit,
    ~on_hidden: ((Typ.t, TyVar.t)) => unit,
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

let hides_member: (Ctx.t, list(Sig.member)) => bool;
let missing_items: (~ana_items: list(Sig.t), list(Sig.t)) => list(Sig.t);
/* A module may have more members than the signature it is checked against in two
   cases, and the others are then left out, values and types alike: one that is
   written out, as nothing else can use them, and any module at which the
   signature is written: `(m : S)`, `let a : S = m`, `module M : S = m`.

   The type [ty] of a module without the members that the signature [ana] does not
   list, and without those of the modules in it. One with a hole item that is left
   out, or that is written out with one ([~has_hole]), is assumed to have those
   that it lacks. [~is_inside]: as a module in another is asked about, whose
   recursive type is not unfolded. */
let narrowed:
  (
    ~self: Typ.t=?,
    ~is_inside: bool=?,
    ~has_hole: bool=?,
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
    ~has_hole: bool=?,
    Ctx.t,
    ~ana: Typ.t,
    Typ.t
  ) =>
  option(Typ.t);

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

let argument_type: (Ctx.t, StaticsBase.Map.t, Exp.t, Typ.t) => option(Typ.t);
