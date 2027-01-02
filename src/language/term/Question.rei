open Definition;

/* THE ONE FORM of a type in a question. Every part of a program is a definition
   whose parameters are the names in it that it needs:

     p(a1, …) = c(t1, …), each t a parameter or some p'(t1', …)

   So a type is a definition at arguments, and its form is the number of what is
   written there and the forms of these. Forms are numbered, so that a type which
   holds one object in many places is gone through once. */
let key: (scope, value) => key;

/* An argument of a definition. */
type argument =
  | Type(value)
  | Module(path);
/* What a name around a part stands for. */
let argument: (env, needed) => argument;
let key_of_argument: (scope, argument) => key;

/* The part as a definition. Those that are written alike have one code. */
let written: (scope, Part.t) => written;

/* The first call on the way to a head whose definition comes back to itself, at
   whatever arguments, None if none does. */
let recursive_call: (scope, seen) => option(closure);

/* [part], right under a binder of a head, with [by] for what that binds. */
let opened: (scope, Part.t, env, ~by: int => unknown, ~self: unknown) => value;

/* The variables of the first, then those that only the second has. */
let union: (list(needed), list(needed)) => list(needed);
/* Where each is among [among]. */
let places: (list(needed), ~among: list(needed)) => list(int);

/* Whether a definition that this type leads to grows (the page, §3), so that there
   can be no end of types below it. */
let grows: (scope, value) => bool;

/* Strongly connected groups in dependency order. */
let groups: (list(int), ~next: int => list(int)) => list(list(int));
