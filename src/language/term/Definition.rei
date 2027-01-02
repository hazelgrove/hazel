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
  mutable found: option(seen),
  /* What it needs, and in which pass of [needs] that was found. */
  mutable needed: option((int, list(need))),
  /* Its one form, and in which round of [written] that was found. */
  mutable key: option((int, key)),
  /* Written as one type again (Typ), and in which scope (Ctx.normal_scope): by the names
     that definitions have there. */
  mutable typ: option((list(Ctx.entry), Typ.t)),
}
/* What was found on the way to a head: the type that has it as it is written,
   and what was reduced before that came, the first first. The last of these is
   what the type is called. */
and seen = {
  head,
  at: value,
  calls: list(closure),
  /* Why it has no head but `?`, if that is by one of these errors in it or in
     what it was reduced to. */
  stuck: option(stuck),
  /* The extension whose labels may collide, if that is why the head is unknown. */
  pending_extension: option(closure),
}
and stuck =
  /* It is needed for its own head. */
  | Needs_itself(need_of_itself)
  /* It is no type function, or takes another number of types. */
  | Misapplied
and need_of_itself = {
  /* The bodies of the definitions that are not contractive for it. */
  only_itself: list(Part.t),
  /* The parts that each need the next, and the last the first. */
  circle: list(Part.t),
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
  /* What is known of its parts, and of what it gives (Known). */
  about: Known.t,
  /* The path that [about] calls [This], None if it is this one. */
  base: option(path),
  /* Whether all the modules that it names are in scope. */
  in_scope: bool,
  /* Whether it is made of what a branch hides, in an argument, too, but for the types in
     it. An argument can be in many places, so this is found where a path is made. */
  has_vectors: bool,
  /* The same as it was written, for showing. */
  called,
  /* What the thing that it is a second name of is known by, as a type. */
  known_as: option(Typ.t),
  mutable needed_by: option((int, list(need))),
  /* Whether it is `•` ([is_open]). */
  mutable open_: option(bool),
  /* The same with the types that it is made with ([path_speaks_of]). */
  mutable speaks_of_vectors: option(bool),
  mutable path_key: option((int, key)),
}
and called =
  | Itself(root)
  | Field_of(called, string)
  | Call_of(called, called)
  | Types_of(called, list(value))
  | View_of(called, value)
and root =
  | Module(TyVar.t)
  | Ended(Grammar.hidden(IdTagged.IdTag.t))
  | The(unknown)
  | Literal(Atom.t)
  | Tuple(list(TupleEntry.t(path)))
  | Unfinished(TermBase.type_provenance)
  /* The self of a signature that is no module's, as in `S..T`. */
  | Nobody
and step =
  | Field(string)
  | Argument(path, Lazy.t(option(value)))
  | Types(list(value))
and need = {
  what: needed,
  /* In a path, where a `?` is a constant. */
  exact: bool,
  /* In a function that is called or in its argument. An argument is told by more than
     its name: by its type and the input of the function it can be a tuple (Compare). */
  given: bool,
  /* Of a signature or a module: the type of it that is meant, or the module in
     it, for a message. */
  member: option(string),
}
and needed =
  | An_unknown(unknown)
  | A_name(TyVar.t)
  /* The signature itself, where it is no module's ([Nobody]). */
  | Of_nobody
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

/* The part at arguments, one after the other. */
type at_args = {
  closures: ObjectTable.t(closure, at_args),
  mutable unknowns: list((unknown, at_args)),
  /* Where these are all the arguments. */
  mutable made: option(value),
};

/* What is found of a part, for one meaning of the names in it. */
type facts = {
  mutable closed: option(value),
  mutable symbolic: option(value),
  at_args,
  mutable needs: option(list(need)),
  mutable written: option(written),
  /* Whether it is met again in what is written out below it. */
  mutable circle: option(Hash_set.t(int)),
  /* Of the calls in the head that it is, with nothing known of the names in it. */
  mutable parts_called: option(list(Part.t)),
};

/* What the names mean. */
type scope = {
  ctx: Ctx.t,
  casts: bool,
  /* What is known of the parts in this scope. It is asked for only for a part that has
     a name in it: to find the scope makes the index of the ctx. */
  known: Lazy.t(ObjectTable.t(Part.t, facts)),
  /* The same of the parts without a name, which mean the same in every scope. None
     for a part that has one. */
  nameless: ObjectTable.t(Part.t, option(facts)),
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
/* The value of type [typ] that is at [root], or at the path that is known of it. */
let at_known: (scope, root, Known.t, value) => path;
/* The module that a value member of the one at the path is. */
let field: (scope, path, string) => path;

let look: (scope, value) => seen;
let head_of: (scope, value) => head;
/* The paths that are the first names of their things already, among those that name
   what [path] does. A step can make a second name of one that was a first: `let n =
   (if true then A else B) in …` goes to `let n = A in …`, and what n is called by, and
   the types in the body, stay the same objects. So this belongs to the entries of
   these names. */
let first_names: (scope, Typ.t) => ObjectTable.t(Typ.t, unit);
/* VALID in the same entries as [first_names] for every path in the parts,
   including the names in their arguments. Only for writing by first names. */
let first_in_parts: (scope, Known.parts) => Known.made;
/* The argument known at an application, with each tuple's labels. */
let argument:
  (~tuple: list(TupleEntry.t(Typ.t)) => Typ.t, Ctx.t, Typ.t, Known.t) =>
  option(Typ.t);
/* The module that a type names as a path, None if it is no path to one. */
let path_of_typ: (scope, Typ.t) => option(path);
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
   alike have one text, with their parts in one order. With [casts], include
   the sites and types of signature holes that a cast must retain. */
let parts_of: (~casts: bool, head) => (string, list(child));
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
   Nor is `type F(?) = F`: it is looked for below a binder also where the number of
   parameters is a hole.

   This looks through type functions and projections, so it says more than the
   usual condition on what is written (Amadio and Cardelli). A definition that is
   not contractive is an error and reads `?` (Kinding), so every type that has
   been read has a head. */
let is_contractive: (Ctx.t, Typ.t) => bool;

/* The calls that led to a head, and those that led to the heads that these need:
   of a type function that is applied, and of what an entry is taken of or that is
   extended. Each part once. It would say the same again, at whatever arguments, as
   what is found of an operand does not depend on them (§1). */
let on_the_way: (scope, seen) => list(closure);

/* The entries `T..l`, applied or not, that a type needs for its own head, or a
   type function at new arguments for its, and that need themselves for theirs, as
   in `type A = (x=A..y, y=A..x)` and `type R = {type F(a) = R..F(a)}`. */
let circle: (scope, value) => list(Part.t);

/* Whether it is `?` at whatever arguments, as a hole and an entry that needs
   itself are. What is only itself, takes parameters without an end or is given
   another number of types than it takes is none: that is a type function still,
   with an error in it. */
let is_unknown_applied: (scope, value) => bool;

type use =
  /* It is not needed. */
  | Idle
  | Compatible
  /* It is needed inside a path, where a `?` is a constant. */
  | Exact;

/* What the type function [fn] needs of each of its parameters, or its entry
   `..l..m` does, for [entry] = [l, m] at the first [params] of them. For a cast
   use the scope of that judgment, which can rely on a hole of a signature
   only where both types have it. */
let uses_of_parameters:
  (scope, ~params: int, ~entry: list(string), value) => list(use);

/* The kind of a type function: how many types it takes, group by group. An entry
   that needs itself ([circle]) is an error and is `?`, so its kind is not known. */
let kind: (scope, value) => TypKind.t;

type asked = [
  | `Functions
  | `Equality
  | `Equation
];
type obstacle =
  | A_function(value)
  | A_hidden(value)
  /* A type of this name, by the signature of a module. */
  | An_abstract(string);
/* What keeps values of a type from being compared, the nearest there is, and the
   names of the members that it is under. [`Functions]: a function only, as when a
   program runs. [`Equation]: in what a signature says that a type is. */
let obstacle: (scope, asked, value) => option((list(string), obstacle));

/* Whether a module or tuple of this type hides a type, at any depth. [by_a_hole]: or
   could, once its holes are filled. */
let hides: (~by_a_hole: bool=?, scope, value) => bool;
/* Whether the labels around a value of this type come to an end: they do not in
   `type R = (x=R)`. */
let labels_end: (scope, value) => bool;
/* Follow `poly` bodies and report an arrow, an unknown, or None for neither. */
let function_form:
  (scope, value) =>
  option(
    [
      | `Arrow
      | `Unknown
    ],
  );
/* Whether a module is in a value of this type, or in what a function of it gives. */
let may_have_module: (scope, value) => bool;
/* For the consistency of module names, an explicit dynamic type leaves
   identity just as open as a hole. Use Typ.has_hole for missing types.
   A head can also have a hole itself: a name that is not written yet, or
   what a hole of a signature can declare. And whether one is anywhere in the tree
   of a type, or in what a path is made with: also in an argument of it, as in
   `F(G@<?>(A)).T`. */
let is_a_hole: head => bool;
let has_a_hole_or_gap: (scope, value) => bool;
/* The same of a path: whether [f], which holds of no [One], holds of a hidden thing in
   it. */
let path_speaks_of: (scope, ~f: Thing.t => bool, path) => bool;
/* Whether it is a type of a thing with a gap ([Thing]), its own type arguments aside. */
let is_of_a_gap: head => bool;
/* Whether a path is `•`: which thing is there depends on a hole. Its abstract types are
   `?`. */
let is_open: (scope, path) => bool;

/* RULE. `Σ..l` is an error if its type needs the ζ of Σ, which has nothing to stand
   for it: the abstract type of Σ that it needs, by its name in Σ. [through]: a
   module `Σ..m` on the way to one of its types, which can need less. Given Σ, it is
   looked at once for all that are asked of it. */
let hidden_by: (~through: bool=?, scope, Typ.t, string) => option(string);

/* All parts along a circular demand, including calls to a sibling. */
let head_circle: (scope, value) => list(Part.t);
