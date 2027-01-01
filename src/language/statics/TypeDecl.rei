/* What a type declaration `type T(a, b) = def` means, in an expression
   (Statics' TyAlias), among the items of a module and among those of a
   signature alike. */
type t = {
  /* The alias as written, and as bound: named by its site (Typ.bind_tvar). */
  written: TyVar.t,
  name: TyVar.t,
  binder: TPat.t,
  params: list(TPat.t),
  /* The definition as written, with its names resolved: the alias, its
     parameters and what is in scope at the declaration. */
  def: Typ.t,
  kind: TypKind.t,
  /* The type function `abs a, b -> def`, recursive when [def] mentions the
     alias. Ill-kinded parts of [def], which are marked where they are
     written, are the unknown type. */
  meaning: Typ.alias_def,
  /* If it is not, it only leads back to itself, which is an error, and [def]
     means `?` (Definition.is_contractive). */
  is_contractive: bool,
  /* The operands that need the alias's own entries to determine its head, as A in
     type A = (a=A.b).a. */
  needs_entries_of_itself: Lazy.t(list(list(Typ.t))),
  /* [meaning] as a type, with every unbound name in it unknown. */
  typ: Typ.t,
  /* What the name stands for while checking its own definition. */
  inside: Typ.t,
  /* The scope on this line, including any needed forward references. */
  peers: Ctx.t,
  /* The scope in which typ is closed, shared by forward declarations. */
  at: Ctx.t,
  /* With the other names still in scope, for the public signature. */
  equation: Typ.t,
  circle: bool,
  previous: bool,
  reexport: bool,
};

/* The declaration `type tpat = def` where [ctx] is in scope. None when
   [tpat] names no alias. */
let resolve: (Ctx.t, TPat.t, Typ.t) => option(t);

/* The name is abstract in ctx while its definition is checked. */
let needs_entries_of_itself: (Ctx.t, TyVar.t, Typ.t) => list(list(Typ.t));

/* [ctx] extended with the alias, standing for [typ] or, by default, for its
   own meaning. */
let bind: (~kind: Ctx.kind=?, Ctx.t, t) => Ctx.t;

/* The scope of the declaration extended with what its definition may mention,
   the alias, abstract unless the written definition refers to it, and
   the parameters. */
let bind_in_def: t => Ctx.t;

/* [ctx], where the alias is bound, extended with the constructors the
   declaration brings into scope: those of the sum its definition leads to
   through names, projections, parentheses and `rec` only. A type application
   on the way stops it, wherever it is met: `type IntOption = Option(Int)`
   must not hide the polymorphic `Some` behind a monomorphic one, and neither
   must an alias of `M.IntOption`. An alias of a parameterized family,
   `type L = M.List`, gets the constructors the family's own definition would
   give it. A literal re-export leaves the constructors in scope unchanged. */
let bind_constructors: (Ctx.t, t) => Ctx.t;

/* [ctx] extended with the parameters of a declaration, each abstract. */
let bind_params: (Ctx.t, list(TPat.t)) => Ctx.t;

/* An item's closed form, or why it has none and binds nothing. */
type sig_item_closed =
  | Item(Sig.t)
  /* Repeats an earlier member's name and kind; the first is the member. */
  | Duplicate(Sig.member)
  /* A `let` whose pattern names no member. */
  | NotAName
  /* A `type` item naming a base type (e.g. `type Int = ...`): marked on its
     pattern, binds and exports nothing. */
  | BaseType;

/* An item of a signature as written, its closed form, and the context it is
   read in: the one outside the signature extended with the earlier members. */
type sig_item_scope =
  pri {
    written: Sig.t,
    closed: sig_item_closed,
    /* The member as [ctx] reads it: the members before it are bound there
       by name, where the closed item says where they are. */
    member: option(Sig.member),
    /* What a type member's line declares there ([resolve]). */
    decl: option(t),
    ctx: Ctx.t,
  };

/* Read the resolved items in order. Type equations can also mention
   themselves and the first later local type of a name. A literal
   re-export or nonrec equation sees only the preceding scope. Head
   parameters are local to the equation in either case. */
let sig_item_scopes:
  (~known: Typ.t => option(TypKind.t)=?, Ctx.t, list(Sig.t)) =>
  list(sig_item_scope);

/* The closed items of [scopes], as a closed signature. */
let closed_of_scopes: list(sig_item_scope) => ClosedSig.t(Sig.t);

/* [ty], its names resolved, with every signature in it closed. In a closed
   signature an item refers to a sibling by where it is, `this.T` or
   `this.I.T` (Grammar.member_ref), and never by name, so a signature can be
   copied, compared and substituted into with no name captured. A member
   `type T(a) = def` is the type function `T = abs a -> def`. An outer alias
   written like a type member is spelled out, as it would read as the member.
   Ill-kinded parts of the items are unknown, as in any type statics holds. */
let close: (~known: Typ.t => option(TypKind.t)=?, Ctx.t, Typ.t) => Typ.t;

/* At the annotation itself a diagnostic can still say which names
   were written free. Before taking the type elsewhere use [read], so
   that a later binding cannot capture them. */
let annotation:
  (~any_kind: bool=?, ~known: Typ.t => option(TypKind.t)=?, Ctx.t, Typ.t) =>
  Typ.t;

/* The type that [ty], a type as written with its names resolved, stands for:
   closed, without projectors, and with ill-kinded parts (Kinding) and unbound
   names unknown. With [any_kind] it may be a type function. [known] gives the
   kinds statics has recorded (Kinding). Every type written
   in a program enters statics through this, or [resolve] for a definition. */
let read:
  (~any_kind: bool=?, ~known: Typ.t => option(TypKind.t)=?, Ctx.t, Typ.t) =>
  Typ.t;

/* [read], in the syntax of types that have been read. A signature as written
   cannot be in the answer, whatever [ty] is. */
let part:
  (~any_kind: bool=?, ~known: Typ.t => option(TypKind.t)=?, Ctx.t, Typ.t) =>
  Part.t;

type reader = (Ctx.t, TPat.t, Typ.t) => option(t);
let with_module:
  (Ctx.t, list(Mod.t), (~forward: bool, Ctx.t, reader) => 'a) => 'a;
