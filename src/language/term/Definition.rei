/* What a written type is, once the names in it stand for something: its head,
   and which of its names it needs. A type is kept as it is written, with what
   its names stand for beside it, so nothing is ever put into it or copied. */

module Typ = TermBase.Typ;

/* A variable that stands for what is not known here: a parameter of a binder
   that was opened, or the module that a signature is read at. */
[@deriving eq]
type unknown =
  /* The parameter, or the self, of a binder around the part that is asked,
     by how many binders further out it is. */
  | Around(int, int)
  | Self_around(int)
  /* The self of a signature that is not in the type, by how many further out
     than the outermost it is. */
  | Self_outside(int)
  | New(int);

/* A type: a part of what is written, and what the names in it stand for. The
   part is never copied, and nothing is put into it. */
type value =
  | Closure(closure)
  | Unknown_type(unknown)
  /* What two parts make, so no part is it. */
  | Made(head)
and closure = {
  part: Part.t,
  env,
  mutable found: option(head),
  /* What it needs, and in which pass of [needs] that was found. */
  mutable needed: option((int, list(need))),
  /* Its one form, and in which round of [written] that was found. */
  mutable key: option((int, key)),
}
/* For each binder around the part, innermost first. */
and env = list(frame)
and frame =
  | Args(array(value))
  | Self(path)
/* What a type is, once it is reduced: a constructor and its parts, or what no
   rule reduces any further. */
and head =
  | Unknown(TermBase.type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Label(string)
  | Variable(variable)
  | List(value)
  | Arrow(value, value)
  | Prod(Part.tuple(value))
  | Sum(ConstructorMap.ordered(value))
  | Abs(option(int), Part.t, env)
  | Poly(option(int), Part.t, env)
  | Sig(Part.signature, env)
  /* An abstract type `P.T`. */
  | Hidden(path, string)
  /* An abstract type function, or one that a variable stands for. */
  | Applied(head, list(value))
and variable =
  | Named(TyVar.t)
  | Unknown_var(unknown)
/* A path by its first name. [typ]: what is known of the module there, which
   can be a view; None if nothing is. An argument can be one object in many
   places, as in `f(p, p)` for p that is such a call too, so what is found of a
   path is kept with it like that of a part. */
and path = {
  root,
  /* The last one first. */
  steps: list(step),
  typ: Lazy.t(option(value)),
  /* Whether all the modules that it names are in scope. */
  in_scope: bool,
  mutable needed_by: option((int, list(need))),
  mutable path_key: option((int, key)),
}
and root =
  | Module(TyVar.t)
  | The(unknown)
  | Literal(Atom.t)
  | Unfinished(TermBase.type_provenance)
  /* The self of a signature that is no module's, as in `S..T`. */
  | Nobody
and step =
  | Field(string)
  | Argument(path)
  | Types(list(value))
and need = {
  what: needed,
  /* In a path, where a `?` is a constant. */
  exact: bool,
}
and needed =
  | An_unknown(unknown)
  | A_name(TyVar.t)
/* A type but for how its variables are called: two have one [id] if they are
   written alike, with other variables. [vars]: the variables, as they come. */
and key = {
  id: int,
  vars: list(needed),
};

/* What is found of a part, as a definition whose parameters are the names in it
   that it needs. */
type written = {
  /* The same for all that are written alike. */
  code: int,
  /* In the order in which they come. */
  params: list(need),
  /* It has the head of this one. */
  is: option(needed),
  grows: Lazy.t(bool),
};

type looked_for =
  /* The head of a part. */
  | Head(Part.t)
  /* A definition, by its name. */
  | Called(Part.definition)
  /* What `..l`, an extension or a path is of. */
  | Operand;

/* What is found of a part, for one meaning of the names in it. */
type facts = {
  mutable closed: option(value),
  mutable symbolic: option(value),
  mutable needs: option(list(need)),
  mutable written: option(written),
  /* It is the body of a definition that is not contractive. */
  mutable only_itself: bool,
};

/* What the names mean. */
type scope = {
  ctx: Ctx.t,
  casts: bool,
  known: ObjectTable.t(Part.t, facts),
};
let facts: (scope, Part.t) => facts;

/* Where the searches are that go on now. */
type search = {
  mutable pass: int,
  mutable round: int,
  mutable settling: bool,
  /* What was looked for, the last first, back from where the search is. */
  mutable on_the_way: list(looked_for),
};
let search: search;

/* [casts]: for a running program, where a hole of a signature is one only at its place. */
let scope: (~casts: bool=?, Ctx.t) => scope;

let of_typ: (scope, Typ.t) => value;
/* [part], with the binders around it standing for these. */
let value: (scope, Part.t, env) => value;
/* The same with nothing known of them. */
let symbolic: (scope, Part.t) => value;
/* A path of no steps, for a module of this type. */
let at_root: (~in_scope: bool=?, root, Lazy.t(option(value))) => path;

let head_of: (scope, value) => head;
/* How many types it takes, by its kind; None if that is not known. */
let arity: (scope, head) => option(int);

let equal_needed: (needed, needed) => bool;
let equal_key: (key, key) => bool;

/* A part of a head. */
type child =
  | Value(value)
  /* In a path, where a `?` is a constant. */
  | In_a_path(value)
  | An_argument(path)
  | Variable_of(need)
  /* Under a binder of the head. */
  | Under(Part.t, env)
  /* What a hole of a signature could name. */
  | In_a_hole(Part.t, env);

/* What a head, or a path, is but for its parts, and these. Two that are written
   alike have one text, with their parts in one order. */
let parts_of: (scope, head) => (string, list(child));
let parts_of_path: path => (string, list(child));

/* The members of a signature in one order, a value apart from a type of its
   name. */
let in_one_order:
  list((string, Part.member)) => list((string, Part.member));

/* The names that a type needs: those that occur in it once it is written out. */
let needs: (scope, value) => list(need);
/* The number of a pass or round whose answers are final ([needed], [key]). */
let for_good: int;

/* Whether [ty] is contractive, for a recursive type or type function: looking
   for its head does not lead back to it. `rec a -> a` is not, nor is what
   `type F = F`, `type F(a) = F([a])` and `type F(a) = Id(F(a))` define. With
   `type G(a) = Fst(a, G(a)) in type F = G(F)` F is not, but G is, as its head
   is its parameter. In `rec x -> rec y -> x` it is the outer one that is not.

   This looks through type functions and projections, so it says more than the
   usual condition on what is written (Amadio and Cardelli). A definition that is
   not contractive is an error and reads `?` (Kinding), so every type that has
   been read has a head. */
let is_contractive: (Ctx.t, Typ.t) => bool;

type use =
  /* It is not needed. */
  | Idle
  | Compatible
  /* It is needed inside a path, where a `?` is a constant. */
  | Exact;

/* What the type function [fn] needs of each of its parameters, or its entry
   `..l..m` does, for [entry] = [l, m] at the first [params] of them. [casts]:
   whether it is for a cast, which can rely on a hole of a signature only where
   both types have it. */
let uses_of_parameters:
  (~casts: bool, Ctx.t, ~params: int, ~entry: list(string), Typ.t) =>
  list(use);
