/* Types that have been read. What decides whether two types are equal, or what
   a type needs, asks this syntax and not Typ's, which is for what is written,
   shown and run. Three things hold of it by its make:

   - Types and paths are two sorts. A type has a path in it only as the owner
     of a member, so nothing that goes through types can take a part of a path
     for a type and reduce it.
   - No type is a signature that nobody has read.
   - A name that is bound in the type is where its binder is, and not a name.
     So a program has finitely many parts, each one object, and an argument is
     put in without copying any of them (Definition). */

/* A part of a type, as it is written. [around]: what binds the names in it,
   innermost first; none if it has none of them. [names]: which of its names are
   bound there. */
type t = {
  id: int,
  typ: TermBase.Typ.t,
  form,
  around: list(binder),
  names: named_around,
  /* Whether its head is being looked for (Definition). */
  mutable busy: bool,
}
and form =
  | Unknown(TermBase.type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  /* The type of a backtick label. */
  | Label(string)
  /* What is not bound in the type: an alias or a type variable. */
  | Name(TyVar.t)
  /* A parameter: how many binders further out, and its place there. */
  | Param(int, int)
  /* The definition around it, or the one of a sibling, by its name. Its body
     is inside of as many binders fewer. */
  | Again(int, definition)
  /* A sibling without a definition, `T` beside `type T`. */
  | Own(int, string)
  /* One of a signature that is not in the type. */
  | Outside(int, Grammar.member_root)
  | List(t)
  | Arrow(t, option(TyVar.t), t)
  | Prod(tuple(t))
  | Sum(ConstructorMap.ordered(t))
  /* `abs`, `poly` and an application take their binders and arguments
     together, as many as were written together; None if that is a hole. A `_`
     for an argument is written out as the function that it makes. */
  | Abs(option(int), t)
  | Poly(option(int), t)
  | Rec(definition)
  | Apply(t, list(t))
  /* `e..l`, for a type e. */
  | Project(t, option(string))
  | Extend(t, t)
  | Sig(signature)
  /* `P.T` */
  | Member(path, string)
  /* What the module at a path has for its type. */
  | Type_of(path)
/* In `(?, x)` the first entry can still take a label, in `((?), x)` it
   cannot. Parentheses count nowhere else, and are gone here. */
and entry('a) = {
  value: TupleEntry.t('a),
  closed: bool,
}
/* [named]: the first entry of each name. [is_open]: whether one of the entries
   could still turn out to have any label. */
and tuple('a) = {
  entries: Lazy.t(list(entry('a))),
  named: string => option('a),
  is_open: Lazy.t(bool),
}
and definition = {
  binder: TPat.t,
  body: Lazy.t(t),
  /* The recursive type itself; None for a member of a signature. */
  whole: option(Lazy.t(t)),
}
and signature = {
  /* The types first. */
  members: list((string, member)),
  /* Those of one name, in this order. */
  named_members: string => list(member),
  /* What its holes could still be filled with. */
  holes: Sig.holes,
  open_items: list(open_item),
}
/* A hole among the items, or an item with a hole for its name. */
and open_item = {
  /* Where it is written. */
  site: Id.t,
  is_whole: bool,
  /* The types that a filling could name, or the item's own. */
  mentions: list(t),
}
and member =
  | Value(t)
  | Manifest(definition)
  /* With so many parameters. */
  | Abstract(int)
and binder =
  | Params(list(TPat.t))
  /* The signature that it is in. */
  | Members(Lazy.t(t))
and path =
  | Root(TyVar.t)
  | Sibling(int, string)
  /* A member of a signature that the whole type is in, so many further out. What
     it is, is not said here. */
  | Beyond(int, string)
  | Select(path, string)
  | Call(path, path)
  | Tuple(list(TupleEntry.t(path)))
  | Instantiate(path, list(t))
  /* `(P : S)`, an argument with fewer members. It is the module P. */
  | Narrow(path, t)
  /* A thing whose name has ended (Grammar.hidden). */
  | Ended(Grammar.hidden(IdTagged.IdTag.t))
  /* What this is known of: the module of so many binders further out. None in a
     type that is not known of a thing. */
  | This(option(int))
  | Literal(Atom.t)
  /* An argument that is not known. */
  | Unfinished(TermBase.type_provenance)
/* What a name in a part is, and how many binders were around its own.
   [signatures]: the same for the signatures around, innermost first. [this]: for
   what it is known of. */
and named_around = {
  depth: int,
  bound: Ctx.TyVarMap.t((int, named)),
  signatures: list(int),
  this: option(int),
}
and named =
  | A_value
  | A_param(int)
  | A_definition(definition);

/* The type that [ty] is, its names resolved and its signatures closed. In a
   program ask [TypeDecl.part], which does that first. One object for one, for
   good, so what is found of a part can be kept with it.

   What is no type, as a `_` or a module, is `?`. A signature that is not closed
   raises [Sig.OpenSignature]. */
let of_typ: TermBase.Typ.t => t;
/* A tuple of paths is an argument too, although it is not a module. */
let argument: TermBase.Typ.t => option(path);
/* The same for a type or a path in what is known of a thing. That is the module of
   the one binder around it. */
let of_known:
  (~parameters: list(TyVar.t), ~relative: bool=?, TermBase.Typ.t) => t;

/* For what the form of a part rules out, as a name without its binder. It
   fails: a `?` would agree with every type, and so hide the mistake. */
let impossible: string => 'a;

/* What a part is reduced by, where it is a call: its function and arguments, what
   it takes an entry of, or the two that it puts together. */
let operands: t => list(t);

let is_value: member => bool;
let type_member: (signature, string) => option(member);
let value_member: (signature, string) => option(t);

let is_open: entry('a) => bool;
let tuple: list(entry('a)) => tuple('a);
/* Each entry is only made when it is asked for. */
let map_tuple: (tuple('a), ~f: 'a => 'b) => tuple('b);
