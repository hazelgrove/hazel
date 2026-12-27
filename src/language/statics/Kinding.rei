/* Kinds of types: a type function has an arrow kind, every other type
   `Type`. Type variables take their kind from the context.

   Both functions here read one judgement of the forms of types. Statics asks it
   for the kind of each written type, once, and records that (Info.typ_kind).
   Who has the infos reads the kind there, or gives them as [known]: the kinds
   recorded of written types (StaticsBase.Map.kind_of), which are then not
   worked out again. A type that is not written in the program, or is judged
   before it has an info, needs none. */

/* The kind of [ty] in [ctx]. A free type variable has the unknown kind. */
let kind_of_typ:
  (~known: Typ.t => option(TypKind.t)=?, Ctx.t, Typ.t) => TypKind.t;

/* The kind and, when found by reducing a projection, the entry
   and the label at which it depends on itself, if any. */
let kind_and_projection:
  (~known: Typ.t => option(TypKind.t), Ctx.t, Typ.t) =>
  (TypKind.t, option((Typ.t, option(Label.t))));

/* The judged definition of an alias or rec type. Its binder is
   abstract in ctx, and its parameters are in scope there. */
let recursive_body: (Ctx.t, TPat.t, list(TPat.t), TypKind.t, Typ.t) => Typ.t;

/* [ty] with every ill-kinded type application replaced by `?`, so a kind
   error marked where it is written does not cascade into a type mismatch
   on the term it annotates. With [any_kind] (default false), [ty] is an
   definition, which may itself be a type function. Each `?` holds the type function it replaces (Typ.ill_kinded).
   Signatures become the tuple types they stand for (Typ.desugar_sig).

   A written type is reduced or normalized only once it has been through here:
   an ill-kinded one may have no normal form. */
let erase_kind_errors:
  (
    ~any_kind: bool=?,
    ~known: Typ.t => option(TypKind.t)=?,
    Ctx.t,
    Typ.t
  ) =>
  Typ.t;
