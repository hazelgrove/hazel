/* Kinds of types: a type function has an arrow kind, every other type
   `Type`. Type variables take their kind from the context.

   The functions here read one judgement of the forms of types. Statics asks it
   for the kind of each written type, once, and records that (Info.typ_kind).
   Who has the infos reads the kind there, or gives them as [known]: the kinds
   recorded of written types (StaticsBase.Map.kind_of), which are then not
   worked out again. A type that is not written in the program, or is judged
   before it has an info, needs none. */

/* The kind of [ty] in [ctx]. A free type variable has the unknown kind. */
let kind_of_typ:
  (~known: Typ.t => option(TypKind.t)=?, Ctx.t, Typ.t) => TypKind.t;

/* A deferred slot has no kind to check and keeps the application a
   type function. A supplied argument with no recorded kind is unknown. */
let slot_kinds:
  (~known: Typ.t => option(TypKind.t), Typ.t) => list(option(TypKind.t));

/* Supply a hole for each argument, including successive argument lists. */
let apply_unknown_args: (Typ.t, TypKind.t) => Typ.t;

/* The entries `T..l`, by their ids, that a judged type needs for its own head and
   that need themselves for theirs (Definition.circle). */
let circle: (Ctx.t, Typ.t) => list(Id.t);

/* The definition to bind inside an alias or rec type, and the checked
   definition for its uses, and whether it is contractive
   (Definition.is_contractive). If not, both are `?`. The binder is abstract in
   ctx, with its parameters in scope. */
let recursive_body:
  (~own: list(TyVar.t)=?, Ctx.t, TPat.t, list(TPat.t), TypKind.t, Typ.t) =>
  (Typ.t, Typ.t, bool);

/* [ty] with every ill-kinded type application replaced by `?`, so a kind
   error marked where it is written does not cascade into a type mismatch
   on the term it annotates. With [any_kind] (default false), [ty] is a
   definition, which may itself be a type function. Each `?` holds the type
   function it replaces (Typ.ill_kinded).
   A signature must be closed (TypeDecl.close), which judges its items.
   In one of those items [own] names enclosing recursive definitions whose
   entries are known only when the whole definition has been read.

   A written type is reduced or normalized only once it has been through here:
   an ill-kinded one may have no normal form. */
let erase_kind_errors:
  (
    ~any_kind: bool=?,
    ~own: list(TyVar.t)=?,
    ~known: Typ.t => option(TypKind.t)=?,
    Ctx.t,
    Typ.t
  ) =>
  Typ.t;
