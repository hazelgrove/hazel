/* What a type declaration `type T(a, b) = def` means, in an expression
   (Statics' TyAlias) and among the items of a module that exports it
   (ModuleHelpers.collect_type_exports) alike. */
type t = {
  /* The alias as written, and as bound: named by its site
     (Typ.bind_tvar). */
  written: TyVar.t,
  name: TyVar.t,
  binder: TPat.t,
  params: list(TPat.t),
  /* The definition with its names resolved: the alias, its parameters and
     what is in scope at the declaration. */
  def: Typ.t,
  kind: TypKind.t,
  /* The type function `abs a, b -> def`, recursive when [def] mentions the
     alias. Ill-kinded parts of [def], which are marked where they are
     written, are the unknown type. */
  meaning: Typ.alias_def,
  /* The reduced and written operands that need the alias's own entries to determine its head,
     as A in type A = (a=A.b).a. */
  needs_entries_of_itself: Lazy.t(list((Typ.t, Typ.t))),
  /* [meaning] as a type, with every unbound name in it unknown. */
  typ: Typ.t,
  /* What the name stands for while checking its own definition. */
  inside: Typ.t,
};

/* The declaration `type tpat = def` where [ctx] is in scope. None when
   [tpat] names no alias. */
let resolve: (Ctx.t, TPat.t, Typ.t) => option(t);

/* The name is abstract in ctx while its definition is checked. */
let needs_entries_of_itself: (Ctx.t, TyVar.t, Typ.t) => list((Typ.t, Typ.t));

/* [ctx] extended with the alias, standing for [typ] or, by default, for its
   own meaning. */
let bind: (~kind: Ctx.kind=?, Ctx.t, t) => Ctx.t;

/* [ctx] extended with what the declaration's own definition may mention:
   the alias, abstract unless the written definition refers to it, and
   the parameters. */
let bind_in_def: (Ctx.t, t) => Ctx.t;

/* [ctx], where the alias is bound, extended with the constructors the
   declaration brings into scope: those of the sum its definition leads to
   through names, projections, parentheses and `rec` only. A type application
   on the way stops it, wherever it is met: `type IntOption = Option(Int)`
   must not hide the polymorphic `Some` behind a monomorphic one, and neither
   must an alias of `M.IntOption`. An alias of a parameterized family,
   `type L = M.List`, gets the constructors the family's own definition would
   give it. */
let bind_constructors: (Ctx.t, t) => Ctx.t;

/* [ctx] extended with the type member a signature's item declares, if any:
   it is in scope in the items after it. */
let bind_sig_item: (Ctx.t, Sig.t) => Ctx.t;
