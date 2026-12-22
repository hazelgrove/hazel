/* Kinds of types: a type function has an arrow kind, every other type
   `Type`. Type variables take their kind from the context. */

/* The kind of [ty] in [ctx]. A free type variable has the unknown kind. */
let kind_of_typ: (Ctx.t, Typ.t) => TypKind.t;

/* [ty] with every ill-kinded type application replaced by `?`, so a kind
   error marked where it is written does not cascade into a type mismatch
   on the term it annotates. With [any_kind] (default false), [ty] is an
   alias definition, which may itself be a type function. With [hold]
   (default false), for a type that terms are checked against rather than
   one that elaborated terms carry, each `?` holds the type function it
   replaces (Typ.ill_kinded). */
let erase_kind_errors:
  (~any_kind: bool=?, ~hold: bool=?, Ctx.t, Typ.t) => Typ.t;
