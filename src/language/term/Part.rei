/* Types that have been read. What decides whether two types are equal, or what
   a type needs, asks this syntax and not Typ's, which is for what is written,
   shown and run. Two things hold of it by its make:

   - Types and paths are two sorts. A type has a path in it only as the owner
     of a member, so nothing that goes through types can take a part of a path
     for a type and reduce it.
   - No type is a signature that nobody has read. In a signature here a sibling
     is always named by where it is. */

type t = Annotated.t(term, IdTagged.IdTag.t)
and term =
  | Unknown(TermBase.type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  /* The type of a backtick label. */
  | Label(string)
  | Var(TyVar.t)
  | List(t)
  | Arrow(t, t)
  | Prod(list(entry))
  | Sum(ConstructorMap.ordered(t))
  /* `abs`, `poly` and an application take their binders and arguments
     together, as many as were written together. A `_` for an argument is
     written out as the function that it makes. */
  | Abs(list(TPat.t), t)
  | Poly(list(TPat.t), t)
  | Rec(TPat.t, t)
  | Apply(t, list(t))
  /* `e..l`, for a type e. */
  | Project(t, string)
  | Extend(t, t)
  | Sig(signature)
  /* `P.T` */
  | Member(owner, string)
  /* What the module at a path has for its type. Reading a signature leaves it
     before `..`, where the signature of a sibling mentions itself. */
  | Type_of(path)
/* In `(?, x)` the first entry can still take a label, in `((?), x)` it
   cannot. Parentheses count nowhere else, and are gone here. */
and entry = {
  value: TupleEntry.t(t),
  closed: bool,
}
and signature = {
  members: list(member),
  /* What its holes could still be filled with, and the types that a filling
     could name. */
  holes: Sig.holes,
  mentions: list(t),
}
and member =
  /* The id of the pattern that names it, if the program has one. */
  | Value(string, Id.t, t)
  | Manifest(string, Id.t, t)
  | Abstract(string, list(TPat.t))
and owner =
  /* The signature that many signatures further out: `T` beside `type T`. */
  | Around(int)
  | At(path)
and path =
  | Root(TyVar.t)
  | Sibling(int, string)
  | Select(path, string)
  | Call(path, path)
  | Instantiate(path, list(t))
  /* `(P : S)`, an argument with fewer members. It is the module P. */
  | Narrow(path, t)
  | Literal(Atom.t)
  /* An argument that is not known. */
  | Unfinished(TermBase.type_provenance);

/* The type that [ty] is, its names resolved and its signatures closed. In a
   program ask [TypeDecl.part], which does that first.

   It always answers. What is no type, as a `_` or a module, is `?`. So is each
   member of a signature that is not closed. */
let of_typ: Typ.t => t;

/* A type that [of_typ] gives this for: without the parentheses and the
   projectors that it was written with. The items of a signature that name
   nothing come last. */
let to_typ: t => Typ.t;
