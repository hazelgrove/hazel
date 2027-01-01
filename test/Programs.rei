open Language;

/* Random programs for laws about running programs: small and well typed, and
   every one ends. Dense in the forms where a type reaches the result or where
   one part reads another:

   - type functions applied at several types, aliases, annotations that say less
     than is known (`?` or the dynamic type), sums, and labels that an annotation gives to an
     expression without them; a label can be written `_` or be a hole,
   - `let`, `type`, `use`, `test`, `theorem` and `module` at the top, inside expressions,
     functions and modules; patterns of several names; one or two recursive
     functions, sometimes beside an integer, a call always on a smaller
     argument; functions with their parameter on the left,
   - modules with a signature or without, in modules and in signatures, read by
     `M.x` or by their labels, and with a type that has parameters, `M.T(Int)`;
     aliases of aliases, a recursive type, one with a parameter, fields of a
     tuple as written, folds,
   - constructors without their argument, functions given one argument of two, by
     its place or its label, and `option_bind`,
   - the operators of Int, Float, String, Bool and lists, `string_length`,
     tuple extension, `|>`, and entries that get two labels from an annotation,
   - ^slider, ^emotion and ^js with literal models, and variables of the same
     names with shadowing,
   - tests, with a hint or without, that run once or several times: in a
     function, or for each entry of a list. A test inside an expression
     can repeat the statement of a theorem using a name they share,
   - functions from Void, the most of them a `case` without rules,
   - what leaves out a part (`if`, `case`, `&&`, `||`), with definitions in it,
   - functions and modules that leave their quantifiers out, those of
     Test_ImplicitQuantificationLaws, used with `@<...>`, mostly at two types;
     a type function, or one in a tuple of one label, also without the label,
   - derivation terms that quote others, functions taken out of a list of
     labeled tuples, modules of which only a type is used, and values that are
     thrown away.

   The result shows an expression, short operations on values in scope, every
   variable at the top and sometimes a module. */

/* What only some laws can have in a program */
type options = {
  /* names are taken again: half of the times a variable takes one that is in
     scope, and variables, modules, types and the constructors of the recursive
     type hide each other. Not inside a module with a signature. */
  shadows: bool,
  /* parts that never get a value: holes, unbound names, operations outside
     their domains, universal propositions, casts that fail,
     and generated livelit models that may not expand. Unbound names
     are static errors, and so are a sum with a constructor twice, a type
     function whose field is read, and some that leave their quantifier out.
     Without this there is a hole only as a value of a
     type function's parameter, of the recursive type where modules hide its
     constructors, or of Void in a function that is never called. */
  stuck: bool,
  /* derivation terms */
  quotations: bool,
  /* the type that a module defines is used after it, as `M.T` */
  module_types: bool,
  /* definitions that leave their quantifiers out. Not in `gen_typed`, which does
     not declare the aliases that their types are written with. */
  quantifiers: bool,
  /* types left unknown: `?` as a type, as a label and for a value, a parameter
     whose type nothing says, and an empty list, an option or a use of the type
     with a parameter without its type. Without this a few of the last two are
     there all the same, and what `option_bind` takes and gives is always
     unknown. */
  unknowns: bool,
  /* how many definitions there are at most at the top, and under 3 the fuel
     of expressions */
  size: int,
};
/* Without shadowing and stuck parts, of size 5 */
let running: options;

/* The text, over several lines. Parser.to_term does not know the derivation
   terms, `parse` reads all, and at once where it can. With `one_result`
   it shows one of the results, chosen at random. */
let gen: (~one_result: bool=?, options) => QCheck.Gen.t(string);
let parse: string => Exp.t;
/* Alternating parity functions e and o, starting with e at the given depth. */
let mutual_recursion: (~binder: string=?, int) => string;
/* Read a member equal to 7 by its label, by let or by case. */
let gen_member_read: QCheck.Gen.t(string);
/* Compare modules through casts or library calls, with matching or mismatched names. */
let gen_member_comparison: QCheck.Gen.t(string);

/* Return an Int after matching a recursive signature projection. */
let projected: (~family: bool, ~nested: bool, string) => string;

/* How the inner module of Box(s) gets its signature. The parameter can
   be hidden behind a previous declaration of the same signature. */
type box_path =
  | Direct
  | Alias
  | Identity
  | NamedApplication
  | Deferred
  | Member
  | NestedMember
  | AppliedMember
  | DependentMember
  | Projection
  | Field
  | Extension;
/* One to three steps, optionally passed through an ordinary or recursive
   family, a tuple or a signature entry, or an applied entry. */
type route;
/* [suffix] leads from the instance to the module of the argument, and
   [written] spells out the signature of the instance around another
   signature in the argument's place. [hides_beside]: a step declares a
   hidden type of its own. */
type box = {
  intro: string,
  view: string,
  impl: option(string),
  suffix: string,
  hides_beside: bool,
  written: string => string,
};

let gen_route: QCheck.Gen.t(route);
/* For evaluation, only families with a finite implementation. */
let gen_finite_route: QCheck.Gen.t(route);
let shrink_route: (route, route => unit) => unit;
let route_aims:
  (~finite: bool, ~minimum: int) => list((string, QuickAndSlow.aim));
let drawn:
  (list((string, QuickAndSlow.aim)), route) => list(QuickAndSlow.aim);
let computed_box:
  (~direct: bool=?, ~argument: string, ~body: string, route) => box;
let gen_box: QCheck.Gen.t(box_path);
/* A declaration of Box, the instance, an implementation, and the way to the
   module of the argument. */
let box:
  (~argument: string, ~body: string, box_path) =>
  (string, string, string, string);

module SignaturePrograms: {
  type observation =
    | Accept
    | Mismatch(string)
    | Unbound(string, string)
    | Gap(string)
    | Captured(string);
  type example = {
    source: string,
    observation,
    client: string,
  };
  let law: (string, example => unit) => list(Alcotest.test_case(unit));
};

/* A law over complete clients using a hidden type through two names. */
let hidden_law:
  (~quick: int, ~count: int, ~parts: int=?, string, string => bool) =>
  list(Alcotest.test_case(unit));

/* Read, printed over several lines, and shrunk */
let arb: options => QCheck.arbitrary(Exp.t);

/* A type and two expressions of it, after `types`, which declares sums and
   aliases, some of them in a module: mostly the type, or a part of it, is named
   by one. A module brings no constructors into scope, so there `value` is
   ascribed. `alone` is a program of the value without that, whose types are not
   in a module. No type of which
   a value keeps a cast to it: none with a function or a label that is a
   hole. */
type typed = {
  types: string,
  typ: string,
  value: string,
  other: string,
  alone: string,
};
let gen_typed: options => QCheck.Gen.t(typed);

/* A vacant argument or the argument tuple of a partial application. */
let has_vacant_slot: Exp.t => bool;

/* An expression in the program replaced by a part of it (so, a definition left
   out) or by a literal of its type, or one entry, arm or module item less, if
   that gives no more static errors than before and the program still ends. If
   statics raises, the smaller program must also make statics raise. */
let shrink: QCheck.Shrink.t(Exp.t);
let show: Exp.t => string;

/* Whether an expression anywhere in the program has this form. */
let has: (Exp.term => bool, Exp.t) => bool;

/* Forms relevant to the coverage of laws. */
let has_quotation: Exp.t => bool;
let has_empty_case: Exp.t => bool;
let has_theorem: Exp.t => bool;
let has_test: Exp.t => bool;
let has_module: Exp.t => bool;

/* For other generators */
let pick: list('a) => QCheck.Gen.t('a);
let percent: int => QCheck.Gen.t(bool);

let gen_int: QCheck.Gen.t(string);

let failed_calls: list((string, InvalidOperationError.t));
let grouped_sum: QCheck.Gen.t(string);
