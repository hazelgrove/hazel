open Language;
open Haz3lcore;

type options = {
  shadows: bool,
  stuck: bool,
  quotations: bool,
  module_types: bool,
  quantifiers: bool,
  unknowns: bool,
  size: int,
};
let running = {
  shadows: false,
  stuck: false,
  quotations: true,
  module_types: true,
  quantifiers: true,
  unknowns: true,
  size: 5,
};

type ty =
  | Int
  | String
  | Bool
  | Float
  /* the parameter of the enclosing type function */
  | Param
  | List(ty)
  | Pair(ty, ty)
  | Arrow(ty, ty)
  /* a labeled tuple, of one field or more. A label can also be `_`, for none,
     or `?`, a hole. */
  | Labeled(list((string, ty)))
  /* the name of a sum that the program declares, and its constructors */
  | Sum(string, list((string, option(ty))))
  /* a recursive type that the program declares, `+ M + N(R)`. A module can have
     the name of a constructor and hide it. */
  | Numeral
  /* a recursive type with a parameter that the program declares,
     `P(a) = + E + F(a, P(a))` */
  | Family(ty)
  /* a quoted expression of the derivation language */
  | Quoted
  /* the type without values, only as what a function takes */
  | Void;

/* `name` can give a name for a type, or for a part of one. */
let rec show = (~name=_ => None, t: ty): string => {
  let show = show(~name);
  switch (name(t), t) {
  | (Some(name), _) => name
  | (None, Int) => "Int"
  | (None, String) => "String"
  | (None, Bool) => "Bool"
  | (None, Float) => "Float"
  | (None, Param) => "a"
  | (None, Quoted) => "ALFAExp"
  | (None, Void) => "Void"
  | (None, Sum(name, _)) => name
  | (None, Numeral) => "R"
  | (None, Family(t)) => "P(" ++ show(t) ++ ")"
  | (None, List(t)) => "[" ++ show(t) ++ "]"
  | (None, Pair(t1, t2)) => "(" ++ show(t1) ++ ", " ++ show(t2) ++ ")"
  | (None, Arrow(t1, t2)) => "(" ++ show(t1) ++ " -> " ++ show(t2) ++ ")"
  | (None, Labeled(fields)) =>
    let field = ((label, t)) => label ++ "=" ++ show(t);
    "(" ++ String.concat(~sep=", ", List.map(fields, ~f=field)) ++ ")";
  };
};

let rec instantiate = (arg: ty, t: ty): ty =>
  switch (t) {
  | Param => arg
  | Int
  | String
  | Bool
  | Float
  | Sum(_)
  | Numeral
  | Quoted
  | Void => t
  | List(t) => List(instantiate(arg, t))
  | Family(t) => Family(instantiate(arg, t))
  | Pair(t1, t2) => Pair(instantiate(arg, t1), instantiate(arg, t2))
  | Arrow(t1, t2) => Arrow(instantiate(arg, t1), instantiate(arg, t2))
  | Labeled(fields) =>
    Labeled(
      List.map(fields, ~f=((label, t)) => (label, instantiate(arg, t))),
    )
  };

/* The constructors of a sum that have a meaning: the first of each name */
let meant = (constructors: list((string, option(ty)))) =>
  List.filteri(constructors, ~f=(i, (name, _)) =>
    !
      List.exists(List.take(constructors, i), ~f=((name', _)) =>
        String.equal(name, name')
      )
  );

/* Whether `t` or a type in it is `what` */
let rec mentions = (what: ty => bool, t: ty): bool =>
  what(t)
  || (
    switch (t) {
    | Int
    | String
    | Bool
    | Float
    | Param
    | Sum(_)
    | Numeral
    | Quoted
    | Void => false
    | List(t)
    | Family(t) => mentions(what, t)
    | Pair(t1, t2)
    | Arrow(t1, t2) => mentions(what, t1) || mentions(what, t2)
    | Labeled(fields) =>
      List.exists(fields, ~f=((_, t)) => mentions(what, t))
    }
  );
let has_arrow =
  mentions(
    fun
    | Arrow(_) => true
    /* No other type is a function itself, and `mentions` looks inside. */
    | _ => false,
  );

/* The type functions are of type `poly a -> args -> result`. */
type signature = {
  args: list(ty),
  result: ty,
};

let signatures = [
  {
    args: [Param],
    result: Param,
  },
  {
    args: [Param, Param],
    result: Param,
  },
  {
    args: [Arrow(Param, Param), Param],
    result: Param,
  },
  {
    args: [Param],
    result: List(Param),
  },
  {
    args: [Param, Int],
    result: Pair(Param, Int),
  },
];

/* The type argument at which a type function's result is `t`, if there is
   one. The results that `signatures` does not have are at none. */
let type_argument = (result: ty, t: ty): option(ty) =>
  switch (result, t) {
  | (Param, t)
  | (List(Param), List(t))
  | (Pair(Param, Int), Pair(t, Int)) => Some(t)
  | _ => None
  };

type names = {
  aliases: list((string, ty)),
  /* what can be read: variables, and also fields of them (`x.a`) and the
     recursive calls allowed (`f(n - 1)`) */
  vars: list((string, ty)),
  type_functions: list((string, signature)),
  /* with the labels of the members, and the types of those that are neither
     modules nor type functions */
  modules: list((string, list((string, option(ty))))),
  /* of the modules that one can be written for */
  signatures: list((string, string)),
  /* the names defined, of all kinds, the last one first */
  defined: list(string),
};
let no_names = {
  defined: [],
  aliases: [],
  vars: [],
  type_functions: [],
  modules: [],
  signatures: [],
};

type scope = {
  options,
  sums: list(ty),
  /* whether the program declares the type with a parameter */
  has_family: bool,
  /* how many names were given */
  count: int,
  /* the names of the innermost module around, or of the program, and those
     from outside of it */
  here: names,
  outside: names,
  /* the name of the innermost module around */
  within: option(string),
  /* whether it is inside a type function, whose parameter is `a` */
  has_param: bool,
};

let aliases = ({ here, outside, _ }) => here.aliases @ outside.aliases;
let vars = ({ here, outside, _ }) => here.vars @ outside.vars;
let type_functions = ({ here, outside, _ }) =>
  here.type_functions @ outside.type_functions;
let modules = ({ here, outside, _ }) => here.modules @ outside.modules;

/* Without what reads one of `names`, as another definition now has the name */
let hide = (names: list(string), scope: scope): scope => {
  let is_kept = ((text, _)) =>
    !
      List.exists(
        String.split_on_chars(text, ~on=['.', '(', ')', ' ']), ~f=word =>
        List.mem(names, word, ~equal=String.equal)
      );
  let hide =
      ({ aliases, vars, type_functions, modules, signatures, defined }) => {
    defined:
      List.filter(defined, ~f=x => !List.mem(names, x, ~equal=String.equal)),
    aliases: List.filter(aliases, ~f=is_kept),
    vars: List.filter(vars, ~f=is_kept),
    type_functions: List.filter(type_functions, ~f=is_kept),
    modules: List.filter(modules, ~f=is_kept),
    signatures: List.filter(signatures, ~f=is_kept),
  };
  {
    ...scope,
    here: hide(scope.here),
    outside: hide(scope.outside),
  };
};

let add_vars = (scope: scope, vars): scope => {
  ...scope,
  count: scope.count + 1,
  here: {
    ...scope.here,
    vars: vars @ scope.here.vars,
  },
};
let define = (name: string, names: names): names => {
  ...names,
  defined: [name, ...names.defined],
};
let add_alias = (scope: scope, name: string, t: ty): scope => {
  /* An alias of the recursive type gives its constructors again, which then
     hide a module of the name. One in a module, `M1.T`, does not. */
  let constructors =
    Poly.equal(t, Numeral) && !String.mem(name, '.') ? ["M", "N"] : [];
  let scope = hide([name, ...constructors], scope);
  {
    ...scope,
    count: scope.count + 1,
    here: {
      ...define(name, scope.here),
      aliases: [(name, t), ...scope.here.aliases],
    },
  };
};

let bind = (scope: scope, x: string, t: ty): scope => {
  let fields =
    switch (t) {
    | Labeled(fields) =>
      List.filter_map(fields, ~f=((label, t)) =>
        List.mem(["_", "?"], label, ~equal=String.equal)
          ? None : Some((x ++ "." ++ label, t))
      )
    /* No other type has fields. */
    | _ => []
    };
  let scope = add_vars(hide([x], scope), [(x, t), ...fields]);
  {
    ...scope,
    here: define(x, scope.here),
  };
};

/* The scope of a definition of these names. One that has a function calls
   itself by them, which might not end, so it does not have them. */
let defining = (scope: scope, names: list(string), t: ty): scope =>
  has_arrow(t) ? hide(names, scope) : scope;

/* The generators take the random state last, as QCheck.Gen's do. */
let pick = QCheck.Gen.oneof_list;
let percent = (p, st) => QCheck.Gen.int_range(1, 100, st) <= p;

/* The variables in `scope` that a derivation term can quote, whose names start
   with $, or the others */
let variables = (scope: scope, ~quotable: bool): list((string, ty)) =>
  List.filter(vars(scope), ~f=((x, _)) =>
    Bool.equal(String.is_prefix(x, ~prefix="$"), quotable)
    && !String.exists(x, ~f=c => Char.equal(c, '.') || Char.equal(c, '('))
  );

/* A new name or, with `shadows`, half of the times one of `few` */
let new_name = (scope: scope, prefix, few, st): string =>
  scope.options.shadows && !List.is_empty(few) && percent(50, st)
    ? pick(few, st) : prefix ++ Int.to_string(scope.count);
let module_name = scope => {
  /* A module that hides a constructor leaves some types without a value. */
  let few = scope.options.unknowns ? ["M", "N"] : ["O", "W"];
  new_name(scope, "M", few);
};
let alias_name = scope => new_name(scope, "T", ["T", "U"]);

/* What can be read from a module by its label: the module, the labels of it, and
   the member. Not the derivation terms, which are not in it. */
let labeled_members = (scope: scope) =>
  List.concat_map(modules(scope), ~f=((m, members)) =>
    List.filter_map(members, ~f=((label, t)) =>
      Option.map(t, ~f=t => (m, members, (label, t)))
    )
  );

/* A name for a variable of type `t`: a new one or, with `shadows`, half of the
   times one that is in scope, and often one of a few */
let name = (~avoid="", scope: scope, t: ty, st): string => {
  let quotable = Poly.equal(t, Quoted);
  let few =
    quotable ? ["$x", "$y"] : ["x", "y", "f", "slider", "emotion", "js"];
  let few = List.filter(few, ~f=x => String.(x != avoid));
  /* Of a parameter's type there is no value but in variables. */
  let is_free = x =>
    scope.options.unknowns
    || !
         List.exists(vars(scope), ~f=((y, t)) =>
           String.equal(x, y) && mentions(Poly.equal(Param), t)
         );
  let few = List.filter(few, ~f=is_free);
  let taken =
    List.filter(variables(scope, ~quotable), ~f=((x, _)) => is_free(x));
  switch (taken) {
  | [_, ..._] as taken when scope.options.shadows && percent(50, st) =>
    fst(pick(taken, st))
  | _ => new_name(scope, quotable ? "$x" : "x", few, st)
  };
};

/* Whether a module has the name of a constructor of the recursive type */
let is_hidden = (scope, constructor) =>
  List.Assoc.mem(modules(scope), constructor, ~equal=String.equal);

let option_of = (t: ty): ty =>
  Sum("Option(" ++ show(t) ++ ")", [("None", None), ("Some", Some(t))]);
/* What an option holds */
let of_option = (t: ty): option(ty) =>
  switch (t) {
  | Sum(name, [("None", None), ("Some", Some(t))])
      when String.is_prefix(name, ~prefix="Option(") =>
    Some(t)
  /* Only `option_of` makes one. */
  | _ => None
  };

let rec gen_ty = (scope, fuel, st): ty =>
  if (fuel == 0) {
    let quoted = scope.options.quotations ? [Quoted] : [];
    pick([Int, Int, String, Bool, Float, ...quoted @ scope.sums], st);
  } else {
    let ty = () => gen_ty(scope, fuel - 1, st);
    let family = scope.has_family ? [`Family] : [];
    let forms = [
      `Base,
      `Base,
      `Base,
      `List,
      `Pair,
      `Arrow,
      `Labeled,
      `Option,
    ];
    switch (pick(family @ forms, st)) {
    | `Base => gen_ty(scope, 0, st)
    | `Family => Family(ty())
    | `Option => option_of(ty())
    | `List => List(ty())
    | `Pair => Pair(ty(), ty())
    | `Arrow => Arrow(percent(20, st) ? Void : ty(), ty())
    | `Labeled =>
      Labeled(
        pick(
          [
            ["a"],
            ["a"],
            ["a", "b"],
            ["b", "a"],
            ["a", "b", "c"],
            ["_", "b"],
            ...scope.options.unknowns ? [["?"], ["a", "?"]] : [],
          ],
          st,
        )
        |> List.map(~f=label => (label, ty())),
      )
    };
  };

/* `t` with an alias for it, or for parts of it, sometimes */
let named = (scope, t: ty, st): string => {
  let name = t =>
    switch (List.filter(aliases(scope), ~f=((_, t')) => Poly.equal(t, t'))) {
    | [_, ..._] as aliases when percent(60, st) =>
      Some(fst(pick(aliases, st)))
    | _ => None
    };
  show(~name, t);
};

let gradual = st => percent(50, st) ? "?" : BaseAtom.dynamic_token;

/* An annotation may intentionally give no information about a value. */
let written = (scope, t: ty, st): string =>
  scope.options.unknowns && percent(10, st)
    ? gradual(st) : named(scope, t, st);

/* An alias of `t` and the scope after it. Only an exact re-export
   may use a previous alias of this name. */
let gen_alias = (scope, t: ty, st): (scope, string) => {
  let alias = alias_name(scope, st);
  let definition =
    List.mem(aliases(scope), (alias, t), ~equal=Poly.equal)
    && percent(40, st)
      ? alias : named(hide([alias], scope), t, st);
  (
    add_alias(scope, alias, t),
    Printf.sprintf("type %s = %s", alias, definition),
  );
};

/* `x` in a pattern, annotated with its type or not. With what is written as the
   annotation, or `?` for none. `is_told`: without one, its type is known all the
   same, by what it is bound to. */
let gen_binder = (~is_told=true, scope, (x, t), st): (string, string) =>
  if (percent(60, st) || !(is_told || scope.options.unknowns)) {
    let annotation = written(scope, t, st);
    (x ++ " : " ++ annotation, annotation);
  } else {
    (x, "?");
  };

/* A pattern of two variables, each annotated or both at once, with labels or
   without, the type of what it is to match, and the annotation of all of it.
   Without that one, two functions would not call each other. */
let gen_tuple_pattern =
    (~recursive=false, scope, (x1, t1), (x2, t2), st): (string, ty, string) => {
  let whole = (x1, x2, t) => {
    let annotation = recursive ? show(t) : written(scope, t, st);
    (Printf.sprintf("(%s, %s) : %s", x1, x2, annotation), t, annotation);
  };
  switch (pick([`Each, `Whole, `Labels], st)) {
  | `Each =>
    let is_told = !recursive;
    let (binder1, _) = gen_binder(~is_told, scope, (x1, t1), st);
    let (binder2, _) = gen_binder(~is_told, scope, (x2, t2), st);
    (Printf.sprintf("(%s, %s)", binder1, binder2), Pair(t1, t2), "?");
  | `Whole => whole(x1, x2, Pair(t1, t2))
  | `Labels =>
    whole("a=" ++ x1, "b=" ++ x2, Labeled([("a", t1), ("b", t2)]))
  };
};

module Quantified = Test_ImplicitQuantificationLaws;

/* The aliases that the types of `Quantified` are written with: what their names
   start with, and the definitions */
let quantified_aliases = (options: options): (string, list(string)) =>
  options.module_types
    ? ("lib.", [Quantified.alias_module])
    : ("Q", Quantified.alias_declarations("Q"));

let rec to_quantified = (t: ty): option(Quantified.typ) => {
  let both = (t1, t2, ~f) =>
    Option.map2(to_quantified(t1), to_quantified(t2), ~f);
  switch (t) {
  | Int => Some(Int)
  | Bool => Some(Bool)
  | List(t) =>
    Option.map(to_quantified(t), ~f=(t): Quantified.typ => List(t))
  | Pair(t1, t2) =>
    both(t1, t2, ~f=(t1, t2): Quantified.typ => Pair(t1, t2))
  | Arrow(t1, t2) =>
    both(t1, t2, ~f=(t1, t2): Quantified.typ => Arrow(t1, t2))
  | String
  | Float
  | Param
  | Labeled(_)
  | Sum(_)
  | Numeral
  | Family(_)
  | Quoted
  | Void => None
  };
};
let rec of_quantified = (t: Quantified.typ): ty =>
  switch (t) {
  | Int => Int
  | Bool => Bool
  | List(t) => List(of_quantified(t))
  | Option(t) => option_of(of_quantified(t))
  | Pair(t1, t2) => Pair(of_quantified(t1), of_quantified(t2))
  | Arrow(t1, t2) => Arrow(of_quantified(t1), of_quantified(t2))
  | Alias(_, _, t) => of_quantified(t)
  | Var(a) => failwith("a use of a type with the variable " ++ a)
  };

/* Of numbers that can also divide */
let float = pick(["0.5", "1.5", "2.25"]);

/* A test of what `condition` gives, with a hint or without */
let gen_test = (condition: string, st): string =>
  pick(["", "", "hint \"a\" ", "hint \"b\" "], st)
  ++ "test "
  ++ condition
  ++ " end";

let digit = st => Int.to_string(QCheck.Gen.int_range(0, 9, st));

/* Compare equal payloads by their export names, directly, through
   casts, or inside a library call. Mismatched names can leave it stuck. */
let gen_member_comparison = st => {
  let n = digit(st);
  let other = Printf.sprintf("{let %s=%s}", pick(["x", "y"], st), n);
  let op = pick(["==", "!="], st);
  "let m={let x="
  ++ n
  ++ "} in "
  ++ pick(
       [
         "(m:?) " ++ op ++ " " ++ other,
         "((m:?):Int) " ++ op ++ " ((" ++ other ++ ":?):Int)",
         "mem([m], " ++ other ++ ")",
         "assoc([(m,true)], " ++ other ++ ")",
       ],
       st,
     );
};

/* Closed calls whose result type fits an Int position, with the reason
   each one must stop. Also used to check several reports in one program. */
let failed_calls: list((string, InvalidOperationError.t)) = [
  ("int_mod(1, 0)", DivideByZero),
  ("head([])", EmptyList),
  ("nth([1], 5)", ListIndexOutOfBounds),
  ("find([1], fun x -> false)", NoMatchingElement),
  ("assoc([(1,2)], 0)", MissingKey),
  ("int_of_float(nan)", NonFiniteFloat),
  ({|int_of_string("a")|}, InvalidOfString),
  ({|string_search("[", "x", 0)|}, InvalidPattern),
  ("int_power(2, -1)", NegativeExponent),
  ("int_divide(1, 0)", DivideByZero),
];

let linked_types = (representation, value) => {
  /* Read the same value through mutually recursive type members.
     The signature deliberately reverses their order. */
  let element = "type T = " ++ representation ++ "; ";
  let link = "type Link = (item=T, more=Links); ";
  let links = "type Links = [Link]; ";
  (
    "{ " ++ links ++ link ++ element ++ "let a : T }",
    "{ "
    ++ element
    ++ link
    ++ links
    ++ "let a = ((item=("
    ++ value
    ++ "), more=[]) : Link).item }",
  );
};

/* A prefix at the end of an operand can take the operator after it.
   Keep these quotations closed so result tests can also evaluate them alone. */
let grouped_sum = st => {
  let prefix =
    pick(["fun x -> x", "if a then b else c", "let x = 1 in x"], st);
  let left =
    percent(50, st)
      ? digit(st) ++ "+(" ++ prefix ++ ")" : "-(" ++ prefix ++ ")";
  Printf.sprintf("of_alfa_exp (%s)+%s end", left, digit(st));
};

let rec gen_exp = (scope: scope, t: ty, fuel: int, st): string => {
  let exp = (~scope=scope, t) => gen_exp(scope, t, fuel - 1, st);
  let written = t => written(scope, t, st);
  let readable =
    List.filter(vars(scope), ~f=((_, t')) => Poly.equal(t, t'));
  let type_functions =
    List.filter_map(type_functions(scope), ~f=((f, { args, result })) =>
      type_argument(result, t) |> Option.map(~f=arg => (f, args, arg))
    );
  if (scope.options.stuck && percent(fuel <= 0 ? 8 : 2, st)) {
    gen_stuck(t, st);
  } else if (!List.is_empty(readable) && percent(fuel <= 0 ? 90 : 35, st)) {
    fst(pick(readable, st));
  } else if (fuel <= 0) {
    gen_intro(scope, t, fuel, st);
  } else {
    let forms = [
      `Intro,
      `Op,
      `Op,
      `Asc,
      `If,
      `Let,
      `Before,
      `Ap,
      `Case,
      `Case,
      `Field,
    ];
    switch (pick([`TypAp, `TypAp, `TypAp, ...forms], st)) {
    | `TypAp when !List.is_empty(type_functions) =>
      let (f, args, arg) = pick(type_functions, st);
      let args =
        List.map(args, ~f=t => "(" ++ exp(instantiate(arg, t)) ++ ")");
      Printf.sprintf("%s@<%s>%s", f, written(arg), String.concat(args));
    | `Intro
    | `TypAp => gen_intro(scope, t, fuel, st)
    | `Op => gen_operation(scope, t, fuel, st)
    | `Asc =>
      let annotation = written(t);
      let e = gen_for(scope, t, ~annotation, fuel - 1, st);
      Printf.sprintf("(%s : %s)", e, annotation);
    | `If =>
      Printf.sprintf("(if %s then %s else %s)", exp(Bool), exp(t), exp(t))
    | `Let =>
      let (scope, definitions) = gen_definition(scope, fuel - 1, st);
      let body = exp(~scope, t);
      "("
      ++ String.concat(List.map(definitions, ~f=d => d ++ " in\n"))
      ++ body
      ++ ")";
    | `Before =>
      switch (pick([`Type, `Use, `Test, `Projector], st)) {
      | `Type =>
        let (scope, alias) = gen_alias(scope, gen_ty(scope, 1, st), st);
        Printf.sprintf("(%s in\n%s)", alias, exp(~scope, t));
      | `Projector => Printf.sprintf("^^fold(%s)", exp(t))
      | `Use => Printf.sprintf("(use Int in\n%s)", exp(t))
      | `Test =>
        /* State and test the same proposition. The theorem does not
           displace a test, and a variable in the proposition must mean
           the same thing on both sides of the fact binding. */
        let fact =
          switch (variables(scope, ~quotable=false)) {
          | [(x, _), ..._] when scope.options.shadows => x
          | _ => "t" ++ Int.to_string(scope.count)
          };
        let statement = exp(Bool);
        let test = gen_test(statement, st);
        Printf.sprintf(
          "(theorem %s = %s in %s;\n%s)",
          fact,
          statement,
          test,
          exp(t),
        );
      }
    | `Field =>
      let other = exp(gen_ty(scope, 0, st));
      let e = exp(t);
      percent(50, st)
        ? Printf.sprintf("(a=%s, b=%s).a", e, other)
        : Printf.sprintf("(a=%s, b=%s).b", other, e);
    | `Ap =>
      let t1 = gen_ty(scope, 1, st);
      let f = exp(Arrow(t1, t));
      if (percent(70, st)) {
        let argument = exp(t1);
        percent(80, st)
          ? Printf.sprintf("%s(%s)", f, argument)
          : Printf.sprintf("((%s) |> (%s))", argument, f);
      } else {
        let annotation = written(t1);
        let argument = gen_for(scope, t1, ~annotation, fuel - 1, st);
        let result = scope.options.unknowns ? gradual(st) : show(t);
        Printf.sprintf(
          "(%s : (%s -> %s))(%s)",
          f,
          annotation,
          result,
          argument,
        );
      };
    | `Case =>
      let t1 = gen_ty(scope, 1, st);
      let arms =
        List.map(gen_arms(scope, t1, st), ~f=((pattern, scope)) =>
          Printf.sprintf("\n| %s => %s", pattern, exp(~scope, t))
        );
      Printf.sprintf("(case %s%s end)", exp(t1), String.concat(arms));
    };
  };
}
/* What a value of type `t` is written as */
and gen_intro = (scope, t, fuel, st): string => {
  let exp = (~scope=scope, t) => gen_exp(scope, t, fuel - 1, st);
  /* A model of the right type need not expand unless it is literal. */
  let model = (t, literal) =>
    scope.options.stuck && fuel > 0 && percent(50, st) ? exp(t) : literal;
  switch (t) {
  | Int when percent(25, st) =>
    Printf.sprintf("^slider(%s)", model(Int, digit(st)))
  | Int => digit(st)
  | String when percent(25, st) =>
    percent(50, st)
      ? Printf.sprintf(
          "^js(%s, %s)",
          model(String, {|"1"|}),
          model(String, {|"1"|}),
        )
      : Printf.sprintf("^emotion(%s)", model(Int, "50"))
  | String => pick(["\"s\"", "\"t\""], st)
  | Bool => pick(["true", "false"], st)
  | Float => float(st)
  | Param =>
    /* In a function whose parameter has the type */
    switch (List.filter(vars(scope), ~f=((_, t)) => Poly.equal(t, Param))) {
    | [_, ..._] as known when !scope.options.unknowns =>
      fst(pick(known, st))
    | _ => "?"
    }
  | Quoted when percent(20, st) => grouped_sum(st)
  | Quoted =>
    let quotable = List.map(variables(scope, ~quotable=true), ~f=fst);
    let operand = () =>
      List.is_empty(quotable) || percent(20, st)
        ? digit(st) : pick(quotable, st);
    Printf.sprintf("of_alfa_exp %s + %s end", operand(), operand());
  | Sum(_, constructors) =>
    let option = Option.is_some(of_option(t));
    let told = written =>
      option ? gen_untold(scope, written, t, st) : written;
    switch (pick(meant(constructors), st)) {
    | (constructor, None) => told(constructor)
    | (constructor, Some(t)) =>
      /* Some need not have an expected payload type to supply missing labels. */
      let argument =
        option
          ? exp(t) : gen_for(scope, t, ~annotation=show(t), fuel - 1, st);
      told(constructor ++ "(" ++ argument ++ ")");
    };
  | Family(t1) =>
    fuel > 0 && percent(60, st)
      ? gen_untold(
          scope,
          Printf.sprintf("F(%s, %s)", exp(t1), exp(t)),
          t,
          st,
        )
      : gen_untold(scope, "E", t, st)
  /* Only read in a function that takes one, which is never called */
  | Void => "(? : Void)"
  | Numeral when is_hidden(scope, "M") => "(? : R)"
  | Numeral =>
    fuel > 0 && !is_hidden(scope, "N") && percent(50, st)
      ? "N(" ++ exp(t) ++ ")" : "M"
  | List(t1) =>
    percent(70, st) ? "[" ++ exp(t1) ++ "]" : gen_untold(scope, "[]", t, st)
  | Pair(t1, t2) => Printf.sprintf("(%s, %s)", exp(t1), exp(t2))
  | Arrow(Void, _) when percent(80, st) =>
    let x = name(scope, Void, st);
    Printf.sprintf("(fun %s : Void -> case %s end)", x, x);
  | Arrow(t1, Sum(_, constructors) as sum)
      when
        percent(40, st)
        && List.exists(meant(constructors), ~f=((_, t)) =>
             Option.exists(t, ~f=Poly.equal(t1))
           ) =>
    /* A constructor without its argument */
    let takes = ((_, t)) => Option.exists(t, ~f=Poly.equal(t1));
    let name = fst(pick(List.filter(meant(constructors), ~f=takes), st));
    /* A bare Some has no argument to determine its type parameter. */
    !scope.options.unknowns && Option.is_some(of_option(sum))
      ? Printf.sprintf("%s@<%s>", name, show(t1)) : name;
  | Arrow(t1, t2) when fuel > 0 && percent(20, st) =>
    gen_partial_application(scope, t1, t2, fuel, st)
  | Arrow(t1, t2) =>
    let x = name(scope, t1, st);
    let annotated = x ++ " : " ++ written(scope, t1, st);
    let binder =
      if (percent(scope.options.unknowns ? 50 : 0, st)) {
        x;
      } else if (String.mem(annotated, '=')) {
        /* FastParse does not know labels there without the parentheses. */
        "(" ++ annotated ++ ")";
      } else {
        annotated;
      };
    let body = exp(~scope=bind(scope, x, t1), t2);
    Printf.sprintf("(fun %s -> %s)", binder, body);
  | Labeled(fields) =>
    let field = ((label, t)) => label ++ "=" ++ exp(t);
    let tuple =
      "(" ++ String.concat(~sep=", ", List.map(fields, ~f=field)) ++ ")";
    /* A projection synthesizes its receiver. When the tuple is read
       through a module, tell the member its type here. In gen_typed a
       constructor may be known only from that type (e.g. L.S), and
       the expectation on .a cannot reach its definition. */
    percent(25, st)
      ? Printf.sprintf("({ let a : %s = %s }.a)", show(t), tuple) : tuple;
  };
}
/* What does not say itself which type it is of, all of `t`: ascribed, mostly,
   where no type is to be left unknown */
and gen_untold = (scope, written, t, st): string =>
  scope.options.unknowns
    ? written : Printf.sprintf("(%s : %s)", written, named(scope, t, st))
/* A function of two arguments that is given one of them, by its place or by its
   label. With labels what is left to give has one too. */
and gen_partial_application = (scope, t1, t2, fuel, st): string => {
  let exp = t => gen_exp(scope, t, fuel - 1, st);
  let other = gen_ty(scope, 0, st);
  switch (t1) {
  /* A single name for the pair hides the value of the abstract type
     from the body. Bind both arguments so the body can return it. */
  | _ when !scope.options.unknowns && mentions(Poly.equal(Param), t1) =>
    let x = name(scope, t1, st);
    let inside = bind(scope, x, t1);
    let y = name(~avoid=x, hide([x], inside), other, st);
    let body = gen_exp(bind(inside, y, other), t2, fuel - 1, st);
    let first = percent(50, st);
    let pair = (a, b) => first ? a ++ ", " ++ b : b ++ ", " ++ a;
    Printf.sprintf(
      "(fun (%s) -> %s)(%s)",
      pair(x ++ " : " ++ show(t1), y ++ " : " ++ show(other)),
      body,
      pair("_", exp(other)),
    );
  | Labeled([(label, t1)])
      when !List.mem(["_", "?"], label, ~equal=String.equal) =>
    let given = String.equal(label, "b") ? "a" : "b";
    let f = exp(Arrow(Labeled([(label, t1), (given, other)]), t2));
    let left = label ++ "=_";
    let argument = given ++ "=" ++ exp(other);
    Printf.sprintf(
      "%s(%s)",
      f,
      percent(50, st) ? left ++ ", " ++ argument : argument ++ ", " ++ left,
    );
  /* A function of any type of argument has one argument that is left. */
  | _ =>
    percent(50, st)
      ? Printf.sprintf(
          "%s(_, %s)",
          exp(Arrow(Pair(t1, other), t2)),
          exp(other),
        )
      : Printf.sprintf(
          "%s(%s, _)",
          exp(Arrow(Pair(other, t1), t2)),
          exp(other),
        )
  };
}
/* What never gets a value */
and gen_stuck = (t: ty, st): string => {
  /* A single field can take the literal as its value. */
  let rec field =
    fun
    | Labeled([(_, t)]) => field(t)
    /* No other shape accepts a literal as its sole field. */
    | t => t;
  let miscast =
    switch (field(t)) {
    /* A parameter could be instantiated at the type of either literal. */
    | Param => "?"
    /* Every remaining target rejects one of these two literals. */
    | target =>
      let value = Poly.equal(target, Int) ? "true" : "1";
      Printf.sprintf("((%s : ?) : %s)", value, show(t));
    };
  let partial =
    switch (t) {
    /* A missing livelit model is a hole. Only the stuck stream
       draws the name on its own. */
    | Int =>
      pick(
        ["(^slider)", "(1 / 0)", "(2 ** (-1))"]
        @ List.map(failed_calls, ~f=fst),
        st,
      )
    | String =>
      pick(
        [
          "(^emotion)",
          "(^js)",
          {|string_sub("a", 1, 1)|},
          {|string_replace("[", "", "")|},
        ],
        st,
      )
    | Float => {|float_of_string("a")|}
    | Bool =>
      pick(
        [
          "(forall x -> true)",
          {|bool_of_string("a")|},
          {|((1 : ?) == ("a" : ?))|},
        ],
        st,
      )
    /* For other types use the failing cast or the parameter hole above. */
    | _ => miscast
    };
  pick(
    [
      "?",
      "nope",
      partial,
      miscast,
      "(let t = (a=1, b=2) in t.c)",
      "(module M = { let x = 1 } in M.y)",
      "(let t = (a=(b=1)) in t.a.c)",
      "(let n = 1 in n.b)",
      "(type A = (a=Int, b=Int) in (? : A..c))",
      "(type A = (a=A..b, b=A..a) in 0)",
      "(a=1, a=2)",
    ],
    st,
  );
}
/* An operator, which may leave out one of its parts. Division and powers have no
   value for some numbers on the right, so those are written here. Not Nat and
   SInt, which have the operators of Int. */
and gen_operation = (scope, t, fuel, st): string => {
  let operation = (operators, t) => {
    let left = gen_exp(scope, t, fuel - 1, st);
    let right = gen_exp(scope, t, fuel - 1, st);
    Printf.sprintf("(%s %s %s)", left, pick(operators, st), right);
  };
  let negation = operator =>
    Printf.sprintf("(%s%s)", operator, gen_exp(scope, t, fuel - 1, st));
  /* Without fuel for the left part, as powers of powers soon are too large. */
  let with_number = (operators, ~number) =>
    Printf.sprintf(
      "(%s %s %s)",
      gen_exp(scope, t, 0, st),
      pick(operators, st),
      number(st),
    );
  switch (t) {
  | _ when scope.options.unknowns && percent(10, st) =>
    let t1 = gen_ty(scope, 0, st);
    let bound = gen_operation(scope, option_of(t1), fuel, st);
    let x = name(scope, t1, st);
    Printf.sprintf(
      "(case %s | None => %s | Some(%s) => %s end)",
      bound,
      gen_exp(scope, t, fuel - 1, st),
      x,
      gen_exp(bind(scope, x, t1), t, fuel - 1, st),
    );
  | Sum(_, constructors) when Option.is_none(of_option(t)) =>
    /* A constructor given to a function */
    switch (
      List.filter_map(meant(constructors), ~f=((constructor, t1)) =>
        Option.map(t1, ~f=t1 => (constructor, t1))
      )
    ) {
    | [] => gen_intro(scope, t, fuel, st)
    | [_, ..._] as taking =>
      let (constructor, t1) = pick(taking, st);
      Printf.sprintf(
        "(fun (k : %s) -> k(%s))(%s)",
        show(Arrow(t1, t)),
        gen_exp(scope, t1, fuel - 1, st),
        constructor,
      );
    }
  | Int when percent(20, st) =>
    Printf.sprintf("string_length(%s)", gen_exp(scope, String, fuel - 1, st))
  | Int when percent(25, st) => negation("-")
  | Int when percent(33, st) =>
    with_number(["**"], ~number=pick(["0", "1", "2"]))
  | Int when percent(20, st) =>
    with_number(["/"], ~number=st =>
      Int.to_string(QCheck.Gen.int_range(1, 9, st))
    )
  | Int => operation(["+", "-", "*"], Int)
  /* A minus is Int's where nothing says the type of what is behind it, as in a
     call of the function that is being defined. */
  | Float when percent(20, st) =>
    Printf.sprintf("(-(%s : Float))", gen_exp(scope, t, fuel - 1, st))
  | Float when percent(30, st) => with_number(["/.", "**."], ~number=float)
  | Float => operation(["+.", "-.", "*."], Float)
  | String => operation(["++"], String)
  | Bool when percent(20, st) => negation("!")
  | Bool when percent(70, st) =>
    switch (pick([`Int, `Float, `Any, `Any, `Any], st)) {
    | `Int => operation(["<", "<=", ">", ">="], Int)
    | `Float => operation(["<.", "<=.", ">.", ">=.", "==.", "!=."], Float)
    | `Any
        when
          scope.options.stuck
          && scope.options.unknowns
          && scope.options.shadows
          && percent(20, st) =>
      "(" ++ gen_member_comparison(st) ++ ")"
    | `Any =>
      let compared =
        pick([Int, Int, String, Bool, List(Int), Pair(Int, String)], st);
      operation(["==", "==", "!="], compared);
    }
  | Bool => operation(["&&", "||"], Bool)
  | Labeled([("a", a), ("b", b)]) =>
    Printf.sprintf(
      "((a=%s) ... (b=%s))",
      gen_exp(scope, a, fuel - 1, st),
      gen_exp(scope, b, fuel - 1, st),
    )
  | List(t1) when percent(65, st) =>
    Printf.sprintf(
      "(%s :: %s)",
      gen_exp(scope, t1, fuel - 1, st),
      gen_exp(scope, t, fuel - 1, st),
    )
  | List(_) => operation(["@"], t)
  | Sum(_) when scope.options.unknowns && Option.is_some(of_option(t)) =>
    let t1 = gen_ty(scope, 0, st);
    Printf.sprintf(
      "option_bind(%s, %s)",
      gen_exp(scope, option_of(t1), fuel - 1, st),
      gen_exp(scope, Arrow(t1, t), fuel - 1, st),
    );
  /* No operator gives any other type. */
  | _ => gen_intro(scope, t, fuel, st)
  };
}
/* The patterns of a `case` that together match all of type `t`, each with the
   scope of its arm */
and gen_arms = (scope, t: ty, st): list((string, scope)) => {
  let binder = (scope, t) => {
    let x = name(scope, t, st);
    (x, bind(scope, x, t));
  };
  let rest = percent(50, st) ? ("_", scope) : binder(scope, t);
  switch (t) {
  | _ when scope.options.stuck && percent(25, st) => [("?", scope), rest]
  | _ when percent(25, st) => [binder(scope, t)]
  | Int => [("0", scope), ("1", scope), rest]
  | String => [("\"s\"", scope), rest]
  | Bool => [("true", scope), ("false", scope)]
  | Numeral when !is_hidden(scope, "M") && !is_hidden(scope, "N") =>
    let (x, scope1) = binder(scope, t);
    [("M", scope), ("N(" ++ x ++ ")", scope1)];
  | List(t1) =>
    let (x, scope1) = binder(scope, t1);
    if (percent(50, st)) {
      [("[]", scope), ("[" ++ x ++ "]", scope1), rest];
    } else {
      let y = name(~avoid=x, hide([x], scope1), t, st);
      [
        ("[]", scope),
        (Printf.sprintf("%s :: %s", x, y), bind(scope1, y, t)),
      ];
    };
  | Family(t1) =>
    let (x, scope1) = binder(scope, t1);
    let y = name(~avoid=x, hide([x], scope1), t, st);
    [
      ("E", scope),
      (Printf.sprintf("F(%s, %s)", x, y), bind(scope1, y, t)),
    ];
  | Sum(_, constructors) =>
    let arms =
      List.map(
        meant(constructors),
        ~f=
          fun
          | (constructor, None) => (constructor, scope)
          | (constructor, Some(t)) => {
              let (x, scope) = binder(scope, t);
              (constructor ++ "(" ++ x ++ ")", scope);
            },
      );
    percent(60, st) ? arms : [List.hd_exn(arms), rest];
  /* Values of the other types are matched whole. */
  | _ => [rest]
  };
}
/* An expression of type `t` where the program says `annotation`, which gives it
   its labels if it has none or not all of them */
and gen_for = (scope, t, ~annotation, fuel, st): string =>
  switch (t) {
  | _
      when
        String.equal(annotation, "?")
        || String.equal(annotation, BaseAtom.dynamic_token) =>
    gen_exp(scope, t, fuel, st)
  /* A tuple with labels of its own does not get the one around it. */
  | Labeled([(_, Labeled(_))]) => gen_exp(scope, t, fuel, st)
  /* Nothing says that a hole is the label. */
  | Labeled([(label, t)]) when String.(label != "?") && percent(60, st) =>
    gen_exp(scope, t, fuel, st)
  | Labeled([_, _, ..._] as fields) when percent(60, st) =>
    let field = ((label, t)) =>
      (percent(30, st) ? label ++ "=" : "") ++ gen_exp(scope, t, fuel, st);
    "(" ++ String.concat(~sep=", ", List.map(fields, ~f=field)) ++ ")";
  /* An expression that is written in full fits any type. */
  | _ => gen_exp(scope, t, fuel, st)
  }

/* Definitions, without the `in` or `;` after each, and the scope after them.
   Mostly it is one. `fuel` bounds what is defined, which is smaller inside
   another expression. */
and gen_definition = (scope: scope, fuel, st): (scope, list(string)) => {
  let quotations = scope.options.quotations;
  let labeled_reads = labeled_members(scope);
  let has_quotable =
    List.exists(vars(scope), ~f=((_, t)) => Poly.equal(t, Quoted));
  if (percent(fuel > 1 ? 20 : 10, st)) {
    gen_module_definition(scope, fuel, st);
  } else if (scope.options.quantifiers && percent(15, st)) {
    gen_quantified_definition(scope, st);
  } else if (can_leave_out(scope) && percent(10, st)) {
    gen_labeled_function(scope, st);
  } else if (!List.is_empty(labeled_reads) && percent(15, st)) {
    gen_read_by_label(scope, pick(labeled_reads, st), st);
  } else if (scope.options.module_types && percent(5, st)) {
    let (scope, alias) = gen_alias(scope, gen_ty(scope, 1, st), st);
    (scope, [alias]);
  } else if (percent(15, st)) {
    gen_projected_definition(scope, st);
  } else if (percent(12, st)) {
    gen_twice_labeled(scope, st);
  } else if (percent(10, st)) {
    (scope, [gen_thrown_away(scope, st)]);
  } else if (percent(10, st)) {
    (scope, [gen_tested(scope, st)]);
  } else if (percent(40, st)) {
    gen_recursive_definition(scope, st);
  } else if (percent(20, st)) {
    gen_tuple_definition(scope, fuel, st);
  } else if (quotations && percent(has_quotable ? 50 : 20, st)) {
    /* Often enough that one quotes another */
    let x = name(scope, Quoted, st);
    let definition = gen_exp(scope, Quoted, 1, st);
    let (binder, _) = gen_binder(scope, (x, Quoted), st);
    (
      bind(scope, x, Quoted),
      [Printf.sprintf("let %s = %s", binder, definition)],
    );
  } else if (List.is_empty(type_functions(scope)) || percent(40, st)) {
    gen_type_function(scope, fuel, st);
  } else if (percent(25, st)) {
    gen_function_definition(scope, fuel, st);
  } else {
    let t = gen_ty(scope, 2, st);
    let x = name(scope, t, st);
    let (binder, annotation) = gen_binder(scope, (x, t), st);
    let body = gen_for(defining(scope, [x], t), t, ~annotation, fuel, st);
    (bind(scope, x, t), [Printf.sprintf("let %s = %s", binder, body)]);
  };
}
/* A tuple with an entry of one label: `let x : (a=(c=Int), b=Int) = (1, 2)`. The
   entry gets two labels from the annotation, one after the other, or one if the
   first is written. */
and gen_twice_labeled = (scope, st) => {
  /* No tuple itself, which would have labels of its own */
  let value = () => {
    let t = gen_ty(scope, 0, st);
    (t, gen_exp(scope, t, 1, st));
  };
  let (inner, entry) = value();
  let (other_t, other) = value();
  let label = pick(["c", "e"], st);
  let fields = [
    ("a", Labeled([(label, inner)]), entry),
    ("b", other_t, other),
  ];
  let fields = percent(50, st) ? fields : List.rev(fields);
  let t = Labeled(List.map(fields, ~f=((l, t, _)) => (l, t)));
  let written =
    List.map(fields, ~f=((l, _, e)) => percent(20, st) ? l ++ "=" ++ e : e);
  let x = name(scope, t, st);
  let scope = bind(scope, x, t);
  (
    add_vars(scope, [(Printf.sprintf("%s.a.%s", x, label), inner)]),
    [
      Printf.sprintf(
        "let %s : %s = (%s)",
        x,
        named(scope, t, st),
        String.concat(~sep=", ", written),
      ),
    ],
  );
}
/* A function, or a module of some, whose quantifiers are left out, and variables
   that are uses of it, of a function mostly two. A module is defined inside an
   expression, as its name is always the same, and so is what is itself in a
   module: a function can come with definitions that no signature has. */
and gen_quantified_definition = (scope, st) => {
  /* No other name of the program has a number as high. */
  let counter = ref(1000 * (1 + scope.count));
  let env: Quantified.env = {
    values:
      List.filter_map(variables(scope, ~quotable=false), ~f=((x, t)) =>
        Option.map(to_quantified(t), ~f=t => (x, t))
      ),
    bound: [],
    aliases: fst(quantified_aliases(scope.options)),
  };
  let fuel = QCheck.Gen.int_range(2, scope.options.size + 1, st);
  let bind_use =
      (~around="", ~name=name(~avoid=""), scope, (use: Quantified.src, t)) => {
    let t = of_quantified(t);
    let x = name(scope, t, st);
    let (binder, _) = gen_binder(scope, (x, t), st);
    let use = around ++ use.implicit;
    let use = String.is_empty(around) ? use : "(" ++ use ++ ")";
    (bind(scope, x, t), Printf.sprintf("let %s = %s", binder, use));
  };
  if (percent(25, st)) {
    let (definition, uses) =
      Quantified.gen_module(~ill=false, counter, env, fuel, st);
    bind_use(~around=definition.implicit, scope, pick(uses, st))
    |> (((scope, use)) => (scope, [use]));
  } else {
    let (definition, gen_use) =
      Quantified.gen_definition(~ill=false, counter, env, fuel, st);
    let first = gen_use(st);
    if (Option.is_some(scope.within)) {
      let (scope, use) = bind_use(~around=definition.implicit, scope, first);
      (scope, [use]);
    } else {
      let definition =
        String.chop_suffix_exn(definition.implicit, ~suffix=" in ");
      let (scope, uses) =
        if (percent(70, st)) {
          /* A new name, as the second use reads what was in scope before. */
          let new_name = (scope, _) =>
            new_name(
              {
                ...scope,
                options: {
                  ...scope.options,
                  shadows: false,
                },
              },
              "x",
              [],
            );
          let (scope, first) = bind_use(~name=new_name, scope, first);
          let (scope, second) = bind_use(scope, gen_use(st));
          (scope, [first, second]);
        } else {
          let (scope, use) = bind_use(scope, first);
          (scope, [use]);
        };
      (scope, [definition, ...uses]);
    };
  };
}
/* A function with its parameter on the left */
and gen_function_definition = (scope, fuel, st) => {
  let t1 = gen_ty(scope, 1, st);
  let t2 = gen_ty(scope, 1, st);
  let t = Arrow(t1, t2);
  let f = name(scope, t, st);
  let x = name(~avoid=f, add_vars(hide([f], scope), []), t1, st);
  let (binder, _) = gen_binder(~is_told=false, scope, (x, t1), st);
  let (result, annotation) = gen_binder(scope, ("", t2), st);
  let inside = bind(defining(scope, [f], t), x, t1);
  let body = gen_for(inside, t2, ~annotation, fuel, st);
  (
    bind(scope, f, t),
    [Printf.sprintf("let %s(%s)%s = %s", f, binder, result, body)],
  );
}
/* Read the members into a labeled tuple for the pattern. A module
   itself does not match a tuple pattern. */
and gen_read_by_label = (scope, (m, members, (label, t)), st) => {
  let tuple =
    "("
    ++ String.concat(
         ~sep=", ",
         List.map(members, ~f=((l, _)) => l ++ "=" ++ m ++ "." ++ l),
       )
    ++ ")";
  let pattern = read =>
    List.map(members, ~f=((l, _)) =>
      l ++ "=" ++ (String.equal(l, label) ? read : "_")
    )
    |> String.concat(~sep=", ");
  let x = name(scope, t, st);
  (
    bind(scope, x, t),
    [
      !scope.options.unknowns || percent(50, st)
        ? Printf.sprintf("let (%s) = %s", pattern(x), tuple)
        : Printf.sprintf(
            "let %s = case (%s : ?) | (%s) => %sm | _ => %s end",
            x,
            tuple,
            pattern(x ++ "m"),
            x,
            gen_exp(defining(scope, [x], t), t, 0, st),
          ),
    ],
  );
}
/* An expression of a type that has the parameter of a type function, as its
   body. Where the quantifier is left out, statics puts it around a function that
   is written there, but not around any expression: that can be an error. */
and gen_for_param = (~left_out, scope, t, fuel, st) => {
  /* Its `a` hides that of a type function around it. */
  let without_param = names => {
    ...names,
    vars:
      List.filter(names.vars, ~f=((_, t)) =>
        !mentions(Poly.equal(Param), t)
      ),
  };
  /* What is defined inside has another name than the function: without that it
     could call itself at an ever larger type, which no limit of steps stops in
     time. */
  let inside = {
    ...scope,
    count: scope.count + 1,
    has_param: true,
    here: without_param(scope.here),
    outside: without_param(scope.outside),
  };
  left_out && !scope.options.stuck
    ? gen_intro(inside, t, fuel, st) : gen_exp(inside, t, fuel, st);
}
/* Whether a type with `a` can leave out its quantifier: inside a type function
   the `a` would be the one of that. */
and can_leave_out = scope => scope.options.quantifiers && !scope.has_param
and gen_type_function = (scope, fuel, st) => {
  let { args, result } as signature = pick(signatures, st);
  let t = List.fold_right(args, ~init=result, ~f=(t1, t2) => Arrow(t1, t2));
  let f = "f" ++ Int.to_string(scope.count);
  let left_out = can_leave_out(scope) && percent(40, st);
  let body = gen_for_param(~left_out, scope, t, fuel, st);
  let here = {
    ...define(f, scope.here),
    type_functions: [(f, signature), ...scope.here.type_functions],
  };
  let t = show(t);
  (
    {
      ...scope,
      count: scope.count + 1,
      here,
    },
    [
      if (left_out) {
        /* Statics puts the quantifier in. */
        Printf.sprintf(
          "let %s : %s = %s",
          f,
          t,
          body,
        );
      } else if (percent(70, st)) {
        Printf.sprintf("let %s : poly a -> %s = typfun a -> %s", f, t, body);
      } else {
        Printf.sprintf("let %s = typfun a -> (%s : %s)", f, body, t);
      },
    ],
  );
}
/* A function of any type in a tuple of one label, with the quantifier and
   perhaps the label left out, and a use of it at a type */
and gen_labeled_function = (scope, st) => {
  let { args, result } = pick(signatures, st);
  let t = List.fold_right(args, ~init=result, ~f=(t1, t2) => Arrow(t1, t2));
  let arg = gen_ty(scope, 1, st);
  let at = instantiate(arg, t);
  let x = name(scope, at, st);
  /* One that is a part of something else does not get the quantifier, unless it
     says its type. */
  let body =
    percent(50, st)
      ? gen_for_param(~left_out=true, scope, t, 2, st)
      : Printf.sprintf(
          "(%s : %s)",
          gen_for_param(~left_out=false, scope, t, 2, st),
          show(t),
        );
  let definition =
    Printf.sprintf(
      "let p%s : (l=%s) = %s",
      x,
      show(t),
      percent(70, st) ? body : "(l=" ++ body ++ ")",
    );
  /* The quantifier is around the tuple: without the application it is a static
     error. */
  let use =
    scope.options.stuck && percent(70, st)
      ? Printf.sprintf("p%s.l", x)
      : Printf.sprintf("(p%s@<%s>).l", x, show(arg));
  let bound = "let " ++ x ++ " : " ++ show(at) ++ " = ";
  (
    bind(scope, x, at),
    /* A signature of the module that it is in would not have the tuple. */
    Option.is_some(scope.within)
      ? [bound ++ "(" ++ definition ++ " in " ++ use ++ ")"]
      : [definition, bound ++ use],
  );
}
/* Two names defined at once, in a tuple */
and gen_tuple_definition = (scope, fuel, st) => {
  let t1 = gen_ty(scope, 1, st);
  let t2 = gen_ty(scope, 1, st);
  let x1 = name(scope, t1, st);
  let scope1 = bind(scope, x1, t1);
  let x2 = name(~avoid=x1, hide([x1], scope1), t2, st);
  let (pattern, t, annotation) =
    gen_tuple_pattern(scope, (x1, t1), (x2, t2), st);
  let definition =
    gen_for(defining(scope, [x1, x2], t), t, ~annotation, fuel, st);
  (
    bind(scope1, x2, t2),
    [Printf.sprintf("let %s = %s", pattern, definition)],
  );
}
/* One recursive function, alone or beside an integer, or two that may call each
   other. A call is on a smaller argument, or on the same one from the second to
   the first. Past 2 the recursion ends at once, so that a program takes few
   steps. */
and gen_recursive_definition = (scope, st) => {
  let f1 = name(scope, Arrow(Int, Int), st);
  let f2 = f1 ++ "g";
  let n = f1 ++ "n";
  let call = (f, argument, t) => (f ++ "(" ++ argument ++ ")", t);
  /* A variable from outside that the first function reads where it ends. With
     `shadows` it has another value around the call before. */
  let read =
    switch (variables(hide([f1, f2, n], scope), ~quotable=false)) {
    | [_, ..._] as outer when percent(60, st) => Some(pick(outer, st))
    | _ => None
    };
  let t1 =
    switch (read) {
    | Some((_, t)) => t
    | None => gen_ty(scope, 1, st)
    };
  let t2 = percent(50, st) ? t1 : gen_ty(scope, 1, st);
  let smaller = n ++ " - 1";
  let is_single = percent(50, st);
  let defined = is_single ? [(f1, t1)] : [(f1, t1), (f2, t2)];
  /* `f1` and `f2` are only read in the calls allowed. */
  let around = hide(List.map(defined, ~f=fst), scope);
  /* After the definition, calls that recurse are read as often as `f` is. */
  let after =
    List.fold(defined, ~init=around, ~f=(scope, (f, t)) =>
      add_vars(
        bind(scope, f, Arrow(Int, t)),
        [call(f, "1", t), call(f, "2", t)],
      )
    );
  let gen_function = (calls, t) => {
    let inside = add_vars(bind(around, n, Int), calls);
    let base =
      switch (read) {
      | Some((x, t1)) when Poly.equal(t, t1) && percent(80, st) => x
      | _ => gen_exp(hide([n], around), t, 1, st)
      };
    let step =
      switch (read) {
      | Some((x, t1)) when scope.options.shadows && percent(80, st) =>
        let definition = gen_intro(defining(inside, [x], t1), t1, 1, st);
        let body =
          switch (List.filter(calls, ~f=((_, t')) => Poly.equal(t, t'))) {
          | [_, ..._] as calls when percent(70, st) => fst(pick(calls, st))
          | _ => gen_exp(bind(inside, x, t1), t, 1, st)
          };
        Printf.sprintf("(let %s = %s in\n%s)", x, definition, body);
      | _ => gen_exp(inside, t, 2, st)
      };
    Printf.sprintf(
      "fun %s -> if (%s < 1) || (%s > 2) then %s else %s",
      n,
      n,
      n,
      base,
      step,
    );
  };
  if (is_single && percent(40, st)) {
    let (pattern, _, _) =
      gen_tuple_pattern(
        ~recursive=true,
        scope,
        (f1, Arrow(Int, t1)),
        (f2, Int),
        st,
      );
    let definition = gen_function([call(f1, smaller, t1)], t1);
    (
      bind(after, f2, Int),
      [Printf.sprintf("let %s = (%s, %s)", pattern, definition, digit(st))],
    );
  } else if (is_single) {
    let (binder, _) =
      gen_binder(~is_told=false, scope, (f1, Arrow(Int, t1)), st);
    let definition = gen_function([call(f1, smaller, t1)], t1);
    (after, [Printf.sprintf("let %s = %s", binder, definition)]);
  } else {
    let (pattern, t, _) =
      gen_tuple_pattern(
        ~recursive=true,
        scope,
        (f1, Arrow(Int, t1)),
        (f2, Arrow(Int, t2)),
        st,
      );
    let smaller = [call(f1, smaller, t1), call(f2, smaller, t2)];
    let definition1 = gen_function(smaller, t1);
    let definition2 = gen_function([call(f1, n, t1), ...smaller], t2);
    /* Labels that are left out come from the annotation, if it has them. */
    let (label1, label2) =
      switch (t) {
      | Labeled(_) when percent(60, st) => ("a=", "b=")
      | _ => ("", "")
      };
    (
      after,
      [
        Printf.sprintf(
          "let %s = (%s%s, %s%s)",
          pattern,
          label1,
          definition1,
          label2,
          definition2,
        ),
      ],
    );
  };
}
/* What a function gives that is taken out of a list of labeled tuples. It closes
   over the argument of the call that made the list. */
and gen_projected_definition = (scope, st) => {
  let t = gen_ty(scope, 0, st);
  let made_from = percent(70, st) ? t : gen_ty(scope, 0, st);
  let argument = gen_ty(scope, 0, st);
  let x = name(scope, t, st);
  /* With a $ it would be the name of a derivation term. */
  let n =
    Option.value(String.chop_prefix(x, ~prefix="$"), ~default=x) ++ "n";
  let made = gen_exp(bind(scope, n, made_from), Arrow(argument, t), 1, st);
  (
    bind(scope, x, t),
    [
      Printf.sprintf(
        "let %s = case (fun %s -> [(a=%s)])(%s).a | [%sf] => %sf(%s) | _ => %s end",
        x,
        scope.options.unknowns
          ? n : Printf.sprintf("(%s : %s)", n, show(made_from)),
        made,
        gen_exp(scope, made_from, 0, st),
        x,
        x,
        gen_exp(scope, argument, 0, st),
        scope.options.unknowns ? "?" : gen_exp(scope, t, 0, st),
      ),
    ],
  );
}
/* `let _ = e`, mostly with `e` a variable in scope: something that is read, but
   that no result shows */
and gen_thrown_away = (scope, st): string => {
  let t =
    List.is_empty(vars(scope))
      ? gen_ty(scope, 1, st) : snd(pick(vars(scope), st));
  let value =
    scope.options.quotations && Poly.equal(t, Quoted) && percent(50, st)
      ? Printf.sprintf(
          "(let $t = of_alfa_typ Num end in of_alfa_typ %s end)",
          pick(["$t -> $t", "$t -> Num", "Num -> $t"], st),
        )
      : gen_exp(scope, t, 0, st);
  "let _ = " ++ value;
}
/* A test that runs once, or once for each of two numbers */
and gen_tested = (scope, st): string =>
  if (scope.options.stuck && percent(25, st)) {
    /* A blocked guard leaves the branches closed over the argument. */
    let x = name(scope, Int, st);
    let condition =
      Printf.sprintf("if %s / 0 == 0 then %s == 0 else %s == 1", x, x, x);
    Printf.sprintf(
      "let _ = (fun (%s : Int) -> %s)(%s)",
      x,
      gen_test(condition, st),
      digit(st),
    );
  } else if (!scope.options.unknowns || percent(50, st)) {
    "let _ = " ++ gen_test(gen_exp(scope, Bool, 1, st), st);
  } else {
    let x = name(scope, Int, st);
    let number = scope => gen_exp(scope, Int, 1, st);
    let condition =
      Printf.sprintf("%s == %s", x, number(bind(scope, x, Int)));
    Printf.sprintf(
      "let _ = map([%s, %s], fun %s -> %s)",
      number(scope),
      number(scope),
      x,
      gen_test(condition, st),
    );
  }
/* A module. Either it has a type, which an ascription after it uses, and then
   its value is mostly not read; or it throws a value away, and its other value
   can be read; or it has a few definitions of any kind, modules and functions
   too. In the first two, a probe captures a variable that the expression as
   evaluated does not have. */
and gen_module_definition = (scope, fuel, st) => {
  let m = module_name(scope, st);
  let scope = add_vars(scope, []);
  /* After it, and with its members. It does not read itself. */
  let after = (scope, members) => {
    let scope = hide([m], scope);
    {
      ...scope,
      here: {
        ...define(m, scope.here),
        modules: [(m, members), ...scope.here.modules],
      },
    };
  };
  let t = gen_ty(scope, 1, st);
  let member = "a";
  switch (pick([`Type, `Thrown_away, `Definitions, `Signed], st)) {
  | `Signed =>
    /* Observe the member through a parameter, a second name, or a
       nested module. A second name can carry the type member too. */
    /* The type member is in scope in the following definition and
       shadows an outer T there, including inside a local annotation. */
    let value = gen_exp(add_alias(scope, "T", t), t, 1, st);
    let (signature, body) =
      if (scope.options.module_types && percent(35, st)) {
        linked_types(show(t), value);
      } else {
        (
          "{ type T = " ++ show(t) ++ "; let a : T }",
          "{ type T = " ++ show(t) ++ "; let a = " ++ value ++ " }",
        );
      };
    let x = name(scope, t, st);
    let def =
      if (!scope.options.module_types || percent(40, st)) {
        Printf.sprintf(
          "let %s = (fun (arg : %s) -> arg.a)(%s)",
          x,
          signature,
          body,
        );
      } else {
        let (second, path) =
          percent(50, st)
            ? ("A", "B") : ("{ module Inner = A }", "B.Inner");
        Printf.sprintf(
          "let %s = (module A : %s = %s in module B = %s in (%s.a : %s.T))",
          x,
          signature,
          body,
          second,
          path,
          path,
        );
      };
    (bind(scope, x, t), [def]);
  | `Type =>
    let value = gen_exp(scope, t, 1, st);
    let t2 = gen_ty(scope, QCheck.Gen.int_range(0, 1, st), st);
    let scope = after(scope, []);
    let scope =
      percent(20, st) ? add_vars(scope, [(m ++ "." ++ member, t)]) : scope;
    /* The type can have a parameter, and is then applied where it is used. */
    let parameter =
      scope.options.module_types && percent(40, st)
        ? Some(gen_ty(scope, 0, st)) : None;
    let (declared, t2) =
      switch (parameter) {
      | Some(arg) => (
          Printf.sprintf("T(a, b) = (b, %s)", show(t2)),
          Pair(arg, t2),
        )
      | None => ("T = " ++ show(t2), t2)
      };
    let (alias, scope) =
      switch (parameter) {
      | Some(arg) =>
        let alias = Printf.sprintf("%s.T(Int, %s)", m, show(arg));
        (alias, add_alias(scope, alias, t2));
      | None when scope.options.module_types =>
        let alias = m ++ ".T";
        (alias, add_alias(scope, alias, t2));
      | None => (show(t2), scope)
      };
    let x = name(scope, t2, st);
    let ascribed = gen_exp(defining(scope, [x], t2), t2, 1, st);
    (
      bind(scope, x, t2),
      [
        Printf.sprintf(
          "module %s = { let %s = %s; type %s }",
          m,
          member,
          value,
          declared,
        ),
        Printf.sprintf("let %s = (%s : %s)", x, ascribed, alias),
      ],
    );
  | `Thrown_away =>
    /* With shadowing, a member can go out of use before being bound again,
       and a name can be bound from itself (possibly unbound when stuck). */
    let has_prefix = scope.options.shadows && percent(50, st);
    let inner = has_prefix ? hide([member, "b"], scope) : scope;
    let prefix =
      has_prefix
        ? Printf.sprintf(
            "let (%s, b) = (1, 2); let _ = %s; ",
            member,
            member,
          )
        : "";
    let value = gen_exp(inner, t, 1, st);
    let thrown_away = gen_thrown_away(inner, st);
    let rebind = "let r = r + 5; let c = r";
    let (extra_vars, suffix) =
      if (scope.options.shadows) {
        let choices =
          ["let c = 0", "let r = 1; " ++ rebind]
          @ (scope.options.stuck ? [rebind] : []);
        ([(m ++ ".c", Int)], "; " ++ pick(choices, st));
      } else {
        ([], "");
      };
    (
      add_vars(after(scope, []), [(m ++ "." ++ member, t), ...extra_vars]),
      [
        Printf.sprintf(
          "module %s = { %s%s; let %s = %s%s }",
          m,
          prefix,
          thrown_away,
          member,
          value,
          suffix,
        ),
      ],
    );
  | `Definitions =>
    /* A signature has every member once, in the order of the module, and no
       derivation term. */
    let is_signed = percent(40, st);
    let inside = {
      ...scope,
      options: {
        ...scope.options,
        shadows: scope.options.shadows && !is_signed,
        quotations: scope.options.quotations && !is_signed,
      },
      here: no_names,
      outside: {
        defined: [],
        aliases: aliases(scope),
        vars: vars(scope),
        type_functions: type_functions(scope),
        modules: modules(scope),
        signatures: [],
      },
      within: Some(m),
    };
    let (inside, items) = gen_definitions(inside, 2, min(fuel - 1, 1), st);
    let of_module = names =>
      List.filter_map(names, ~f=((text, x))
        /* A derivation term does not name a member. */
        =>
          String.is_prefix(text, ~prefix="$")
            ? None : Some((m ++ "." ++ text, x))
        );
    let { aliases, vars, type_functions, modules, signatures, defined } =
      inside.here;
    let is_label = ((text, _)) =>
      !String.exists(text, ~f=c => String.mem(".($", c));
    let values = List.filter(vars, ~f=is_label);
    let functions = List.filter(type_functions, ~f=is_label);
    let inner = List.filter(modules, ~f=is_label);
    let has_quotation =
      List.exists(vars, ~f=((x, _)) => String.is_prefix(x, ~prefix="$"));
    /* The members have to be written in the order of the module. */
    let in_order = named =>
      List.filter_map(List.rev(defined), ~f=x =>
        List.Assoc.find(named, x, ~equal=String.equal)
      );
    let members =
      List.map(values, ~f=((x, t)) => (x, Some(t)))
      @ List.map(functions, ~f=((f, _)) => (f, None))
      @ List.map(inner, ~f=((m, _)) => (m, None))
      |> List.map(~f=((x, _) as member) => (x, member));
    let members =
      List.map(in_order(members), ~f=((label, t)) =>
        (label, has_quotation ? None : t)
      );
    let inner_signatures = List.filter(signatures, ~f=is_label);
    /* It needs one of every module in it. */
    let signature =
      if (List.is_empty(members)
          || List.length(inner_signatures) < List.length(inner)
          || !is_signed) {
        None;
      } else {
        let value = ((x, t)) => Printf.sprintf("let %s : %s", x, show(t));
        let poly = ((f, { args, result })) => {
          let t =
            List.fold_right(args, ~init=result, ~f=(t1, t2) =>
              Arrow(t1, t2)
            );
          Printf.sprintf("let %s : poly a -> %s", f, show(t));
        };
        let alias = ((name, t)) =>
          Printf.sprintf("type %s = %s", name, show(t));
        let named = (show, names) =>
          List.map(names, ~f=((x, _) as named) => (x, show(named)));
        let items =
          named(alias, List.filter(aliases, ~f=is_label))
          @ named(value, values)
          @ named(poly, functions)
          @ named(
              ((m, signature)) =>
                Printf.sprintf("module %s : %s", m, signature),
              inner_signatures,
            )
          |> in_order;
        Some("{ " ++ String.concat(~sep="; ", items) ++ " }");
      };
    let scope = after(scope, members);
    (
      {
        ...scope,
        count: inside.count,
        here: {
          ...scope.here,
          aliases: of_module(aliases) @ scope.here.aliases,
          vars: of_module(vars) @ scope.here.vars,
          type_functions:
            of_module(type_functions) @ scope.here.type_functions,
          modules: of_module(modules) @ scope.here.modules,
          signatures:
            Option.to_list(Option.map(signature, ~f=text => (m, text)))
            @ scope.here.signatures,
        },
      },
      [
        Printf.sprintf(
          "module %s%s = {\n%s\n}",
          m,
          Option.value_map(signature, ~default="", ~f=text => " : " ++ text),
          String.concat(~sep=";\n", items),
        ),
      ],
    );
  };
}
/* At most `max` definitions, one after the other */
and gen_definitions = (scope, max, fuel, st): (scope, list(string)) =>
  List.init(QCheck.Gen.int_range(1, max, st), ~f=Fn.id)
  |> List.fold_map(~init=scope, ~f=(scope, _) =>
       gen_definition(scope, fuel, st)
     )
  |> (((scope, definitions)) => (scope, List.concat(definitions)));

/* The types that a program declares first: sums and aliases */
let gen_types = (options: options, st): (scope, list(string)) => {
  let scope = {
    options,
    sums: [],
    has_family: percent(40, st),
    count: 0,
    here: no_names,
    outside: no_names,
    within: None,
    has_param: false,
  };
  let sums =
    percent(50, st)
      ? [
        Sum(
          "S",
          [
            ("A", None),
            ("B", Some(gen_ty(scope, 1, st))),
            ...percent(50, st) ? [("C", Some(Int))] : [],
          ]
          /* Once more, which is an error and has no meaning */
          @ (options.stuck && percent(30, st) ? [("A", Some(Int))] : []),
        ),
      ]
      : [];
  let sums = percent(30, st) ? [Numeral, ...sums] : sums;
  let scope = {
    ...scope,
    sums,
  };
  let declare_sum = t =>
    switch (t) {
    | Sum(name, constructors) =>
      let constructor = (
        fun
        | (c, None) => c
        | (c, Some(t)) => c ++ "(" ++ show(t) ++ ")"
      );
      let constructors = List.map(constructors, ~f=constructor);
      /* FastParse knows three only with a `+` before the first. */
      Printf.sprintf(
        "type %s = + %s",
        name,
        String.concat(~sep=" + ", constructors),
      );
    | Numeral => "type R = + M + N(R)"
    /* `sums` has only the types that a program declares, so any other is a
       mistake here. */
    | _ => failwith("not a sum: " ++ show(t))
    };
  let (scope, aliases) =
    List.init(QCheck.Gen.int_range(0, 2, st), ~f=Fn.id)
    |> List.fold_map(~init=scope, ~f=(scope, _) =>
         gen_alias(scope, gen_ty(scope, 1, st), st)
       );
  let family = scope.has_family ? ["type P(a) = + E + F(a, P(a))"] : [];
  (scope, family @ List.map(sums, ~f=declare_sum) @ aliases);
};

let written_out = definitions =>
  String.concat(List.map(definitions, ~f=d => d ++ " in\n"));

let with_quantified_aliases = (options, program) => {
  let (prefix, aliases) = quantified_aliases(options);
  String.is_substring(program, ~substring=prefix)
    ? written_out(aliases) ++ program : program;
};

/* An integer expression with its local type declarations. */
let gen_int = st => {
  let (scope, types) = gen_types(running, st);
  "("
  ++ with_quantified_aliases(
       running,
       written_out(types) ++ gen_exp(scope, Int, 2, st),
     )
  ++ ")";
};

let mutual_recursion = (~binder="(e, o)", calls: int) =>
  Printf.sprintf(
    {|let %s = (
  fun n -> if n == 0 then true else o(n - 1),
  fun n -> if n == 0 then false else e(n - 1)) in
e(%d)|},
    binder,
    calls,
  );

/* Exercise a member read as the result of the program. A suspended
   match can otherwise be hidden behind an unused binding. */
let gen_member_read = st => {
  let (scope, types) = gen_types(running, st);
  let field = ("target", Some(Int));
  let (body, members) =
    percent(50, st)
      ? ("let target=7", [field])
      : ("let z=true; let target=7", [("z", Some(Bool)), field]);
  let (scope, definitions) =
    gen_read_by_label(scope, ("Owner", members, ("target", Int)), st);
  written_out(types @ ["module Owner={" ++ body ++ "}", ...definitions])
  ++ fst(List.hd_exn(vars(scope)));
};

let gen = (~one_result=false, options: options, st): string => {
  let (scope, types) = gen_types(options, st);
  let fuel = min(options.size, 3);
  let (scope, definitions) = gen_definitions(scope, options.size, fuel, st);
  /* Most operators inside a function or a branch are never reached. Put
     short operations in the result too, using the bindings in scope. */
  let operation = types => gen_operation(scope, pick(types, st), 1, st);
  let operations = [
    operation([Int, Int, Float]),
    operation([Bool, Bool, String]),
    operation([List(Int), Labeled([("a", Int), ("b", String)])]),
  ];
  let shown =
    [
      gen_exp(scope, gen_ty(scope, 1, st), fuel, st),
      ...operations @ List.map(vars(scope), ~f=fst),
    ]
    @ (
      switch (modules(scope)) {
      | [_, ..._] as modules when percent(30, st) => [
          fst(pick(modules, st)),
        ]
      | _ => []
      }
    );
  /* Showing one result avoids unrolling every recursive call at once. */
  let result =
    one_result ? pick(shown, st) : String.concat(~sep=", ", shown);
  let program = written_out(types @ definitions) ++ "(" ++ result ++ ")";
  with_quantified_aliases(options, program);
};

type typed = {
  types: string,
  typ: string,
  value: string,
  other: string,
  alone: string,
};
/* Whether a cast of a value of type `t` to `t` can stay around it: that of a
   function does, and one with a label that is a hole */
let rec keeps_cast = (t: ty): bool =>
  mentions(
    fun
    | Arrow(_) => true
    | Labeled(fields) =>
      List.exists(fields, ~f=((label, _)) => String.equal(label, "?"))
    | Sum(_, constructors) =>
      List.exists(constructors, ~f=((_, t)) =>
        Option.exists(t, ~f=keeps_cast)
      )
    /* `mentions` looks inside the others. */
    | _ => false,
    t,
  );
let rec gen_typed = (options: options, st): typed => {
  let (scope, types) = gen_types(options, st);
  /* A part often has an alias, and so has all of it. */
  let (scope, inner) = gen_alias(scope, gen_ty(scope, 1, st), st);
  let part = snd(pick(aliases(scope), st));
  keeps_cast(part)
    ? gen_typed(options, st) : gen_two(scope, part, types @ [inner], st);
}
and gen_two = (scope, part, types, st) => {
  let t =
    pick(
      [
        part,
        List(part),
        Pair(part, Int),
        Labeled([("a", part), ("b", Int)]),
      ],
      st,
    );
  let (scope, outer) = gen_alias(scope, t, st);
  let types = types @ [outer];
  let typ = named(scope, t, st);
  let wrap = percent(25, st);
  let typ = wrap ? "{ let a : " ++ typ ++ " }" : typ;
  let generate = fuel => {
    let e = gen_exp(scope, t, fuel, st);
    wrap ? "{ let a = " ++ e ++ " }" : e;
  };

  if (percent(30, st)) {
    /* Even without fuel a value can carry an annotation. Only [alone]
       sees the type names outside L. */
    let value = generate(0);
    let of_module =
      Str.global_replace(
        Str.regexp({|\b\([TU][0-9]*\|R\|S\|P\)\b|}),
        {|L.\1|},
      );
    {
      types: "module L = { " ++ String.concat(~sep="; ", types) ++ " } in\n",
      typ: of_module(typ),
      value: Printf.sprintf("(%s : %s)", of_module(value), of_module(typ)),
      other: of_module(generate(0)),
      alone: written_out(types) ++ value,
    };
  } else {
    let types = written_out(types);
    let value = generate(1);
    {
      types,
      typ,
      value,
      other: generate(1),
      alone: types ++ value,
    };
  };
};

let parse = (src: string): Exp.t =>
  switch (
    FastParse.of_text(~materialize=Triggers.invoked_projector, ~root=Exp, src)
  ) {
  | Some(segment) => MakeTerm.go(segment).term
  /* Derivation quotations still require the editor. */
  | None => Test_Evaluator_Prelude.parse_exp(src)
  };

/* Match a value after the local signature that names its recursive
   type has left scope. The empty list and Leaf use no hidden value. */
let projected = (~family, ~nested, result) => {
  let (member, label, value, pattern) =
    family
      ? ("type T(a) = + Leaf + Node(T(a), a)", "T(Int)", "Leaf", "Leaf")
      : ("type T = [T]", "T", "[]", "[]");
  let signature = nested ? "module P : { " ++ member ++ " }" : member;
  let prefix = nested ? "S..P.." : "S..";
  Printf.sprintf(
    "case (type S = { %s } in (%s : %s%s)) | %s => (%s) | _ => 0 end",
    signature,
    value,
    prefix,
    label,
    pattern,
    result,
  );
};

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
type entry =
  | Whole
  | TupleEntry
  | SignatureEntry
  | AppliedEntry;
type family =
  | Wraps({
      entry,
      inside: box_path,
      depth: int,
      cycle: int,
    })
  | Shifts(int);
type route = {
  steps: list(box_path),
  family: option(family),
};
type box = {
  intro: string,
  view: string,
  impl: option(string),
  suffix: string,
  hides_beside: bool,
  written: string => string,
};
let box_paths = [
  (Direct, "direct parameter"),
  (Alias, "sibling alias S"),
  (Identity, "sibling identity F(s)"),
  (NamedApplication, "sibling alias of F(s)"),
  (Deferred, "deferred application"),
  (Member, "sibling path K.S"),
  (NestedMember, "sibling path K.L.S"),
  (AppliedMember, "sibling path K.S via F(s)"),
  (DependentMember, "sibling path K.S beside a hidden type"),
  (Projection, "sibling projection F(s)..S"),
  (Field, "sibling tuple field"),
  (Extension, "overriding tuple field"),
];
let entries = [
  (Whole, "recursive family"),
  (TupleEntry, "recursive tuple entry"),
  (SignatureEntry, "recursive signature entry"),
  (AppliedEntry, "applied recursive entry"),
];
let gen_box = QCheck.Gen.oneof_list(List.map(box_paths, ~f=fst));
let routes = (~finite) => {
  open QCheck.Gen;
  let all =
    List.filter_map(box_paths, ~f=((step, _)) =>
      Option.some_if(Poly.(step != Direct), step)
    );
  let step = oneof_list(all);
  /* A family has no hidden type of its own. */
  let step_inside =
    oneof_list(List.filter(all, ~f=x => Poly.(x != DependentMember)));
  let wraps = {
    let* entry = oneof_list(List.map(entries, ~f=fst))
    and* inside = oneof_weighted([(1, pure(Direct)), (2, step_inside)])
    and* depth = oneof_list_weighted([(4, 1), (3, 2), (2, 3)]);
    let+ cycle =
      Poly.(entry == Whole)
        ? pure(1) : oneof_list_weighted([(3, 1), (2, 2), (1, 3)]);
    Wraps({
      entry,
      inside,
      depth,
      cycle,
    });
  };
  let shifts = map(n => Shifts(n), int_range(1, 3));
  let family = finite ? wraps : oneof_weighted([(4, wraps), (1, shifts)]);
  let+ steps =
    oneof_weighted([
      (1, pure([Direct])),
      (12, list_size(int_range(1, 3), step)),
    ])
  and+ family = option(~ratio=0.7, family);
  {
    steps,
    family,
  };
};

let gen_route = routes(~finite=false);
let gen_finite_route = routes(~finite=true);

/* Shrink the derivation, preserving its declarations and owner paths. */
let shrink_route = ({ steps, family }, yield) => {
  if (List.length(steps) > 1) {
    List.iteri(steps, ~f=(i, _) =>
      yield({
        steps: List.filteri(steps, ~f=(j, _) => i != j),
        family,
      })
    );
  };
  if (Poly.(steps != [Direct])) {
    yield({
      steps: [Direct],
      family,
    });
  };
  let smaller = f =>
    yield({
      steps,
      family: Some(f),
    });
  switch (family) {
  | None => ()
  | Some(f) =>
    yield({
      steps,
      family: None,
    });
    switch (f) {
    | Shifts(n) =>
      if (n > 1) {
        smaller(Shifts(n - 1));
      }
    | Wraps(w) =>
      if (w.depth > 1) {
        smaller(
          Wraps({
            ...w,
            depth: w.depth - 1,
          }),
        );
      };
      if (w.cycle > 1) {
        smaller(
          Wraps({
            ...w,
            cycle: w.cycle - 1,
          }),
        );
      };
      if (Poly.(w.inside != Direct)) {
        smaller(
          Wraps({
            ...w,
            inside: Direct,
          }),
        );
      };
    };
  };
};
let is_computed_inside = "a step inside the family";
let is_nested = "the family at itself";
let is_deep = "the family at itself twice";
let is_mutual = "entries naming one another";
let is_shifting = "arguments that change at each call";
let describe = ({ steps, family }) => {
  let used = x => List.mem(steps, x, ~equal=Poly.equal);
  List.filter_map(box_paths, ~f=((step, name)) =>
    Option.some_if(used(step), name)
  )
  @ [
    List.length(steps) == 1
      ? "1 signature step"
      : Int.to_string(List.length(steps)) ++ " signature steps",
  ]
  @ (
    switch (family) {
    | None => []
    | Some(Shifts(_)) => [is_shifting]
    | Some(Wraps({ entry, inside, depth, cycle })) =>
      [List.Assoc.find_exn(entries, entry, ~equal=Poly.equal)]
      @ (Poly.(inside != Direct) ? [is_computed_inside] : [])
      @ (depth > 1 ? [is_nested] : [])
      @ (depth > 2 ? [is_deep] : [])
      @ (cycle > 1 ? [is_mutual] : [])
    }
  );
};

/* One step: the items that go before, named by [id], and what then
   computes to [t], or to [around(t)] if the step puts [t] in a larger
   signature. The items are those of a signature if [declared], else of a
   module that implements it. */
let signature_step = (~declared, ~id, step, t) => {
  let fmt = Printf.sprintf;
  let (p, q, k) = ("P" ++ id, "Q" ++ id, "K" ++ id);
  let is = declared ? ":" : "=";
  switch (step) {
  | Direct => ("", t)
  | Alias => (fmt("type %s=%s; ", p, t), p)
  | Identity => (fmt("type %s(a)=a; ", p), fmt("%s(%s)", p, t))
  | NamedApplication => (
      fmt("type %s(a)=a; type %s=%s(%s); ", p, q, p, t),
      q,
    )
  | Deferred => (fmt("type %s(a,b)=b; ", p), fmt("%s(Int, _)(%s)", p, t))
  | Field => (fmt("type %s=(field=%s); ", p, t), p ++ "..field")
  | Extension => (
      fmt("type %s=(field=Bool) ... (field=%s); ", p, t),
      p ++ "..field",
    )
  | Member => (fmt("module %s%s{type S=%s }; ", k, is, t), k ++ ".S")
  | NestedMember => (
      fmt("module %s%s{module L%s{type S=%s } }; ", k, is, is, t),
      k ++ ".L.S",
    )
  | AppliedMember =>
    let family = fmt("type %s(a)={type S=a}; ", p);
    let member =
      declared
        ? fmt("module %s:%s(%s); ", k, p, t)
        : fmt("module %s={type S=%s }; ", k, t);
    (family ++ member, k ++ ".S");
  | DependentMember => (
      fmt(
        "module %s%s{type U%s; type S={type W=U; module L:%s } }; ",
        k,
        is,
        declared ? "" : "=Bool",
        t,
      ),
      k ++ ".S",
    )
  | Projection => (
      fmt("type %s(a)={type S=a}; ", p),
      fmt("%s(%s)..S", p, t),
    )
  };
};
let around = (~declared, ~id, step, t) =>
  switch (step) {
  | DependentMember =>
    declared
      ? Printf.sprintf("{type W=K%s.U; module L:%s }", id, t)
      : Printf.sprintf("{type W=Bool; module L=%s }", t)
  | Direct
  | Alias
  | Identity
  | NamedApplication
  | Deferred
  | Member
  | NestedMember
  | AppliedMember
  | Projection
  | Field
  | Extension => t
  };

/* What a family needs to know: its definition, the instance at a type, the
   signature (or the module, unless [declared]) that this instance is around
   [inner], and the way from there to [inner]. */
type instance = {
  definition: string,
  at: string => string,
  spelled: (~declared: bool, ~argument: string, string) => string,
  way: string,
};
let instance_of = family => {
  let fmt = Printf.sprintf;
  let is = declared => declared ? ":" : "=";
  switch (family) {
  | None => {
      definition: "",
      at: Fn.id,
      spelled: (~declared as _, ~argument as _, inner) => inner,
      way: "",
    }
  /* R(a0,a1)={module J:a0;module Next:R(a1,a1)} has the last argument at
     J after one call. No module implements it, as it never ends. */
  | Some(Shifts(n)) =>
    let calls = args => fmt("R(%s)", String.concat(~sep=",", args));
    let a = i => "a" ++ Int.to_string(i);
    let level = (first, next) =>
      fmt("{module J:%s;module Next:%s }", first, next);
    {
      definition:
        fmt(
          "type %s=%s in ",
          calls(List.init(n + 1, ~f=a)),
          level(a(0), calls(List.init(n, ~f=i => a(i + 1)) @ [a(n)])),
        ),
      at: t => calls(List.init(n, ~f=_ => "{}") @ [t]),
      spelled: (~declared as _, ~argument, inner) =>
        Fn.apply_n_times(
          ~n,
          level("{}"),
          level(inner, calls(List.init(n + 1, ~f=_ => argument))),
        ),
      way: String.concat(List.init(n, ~f=_ => ".Next")) ++ ".J",
    };
  | Some(Wraps({ entry, inside, depth, cycle })) =>
    let within = (~declared, t) =>
      signature_step(~declared, ~id="", inside, t);
    let level = (~declared, ~back, t, inner) =>
      fmt(
        "{%smodule J%s%s;let back%s%s }",
        fst(within(~declared, t)),
        is(declared),
        inner,
        is(declared),
        back,
      );
    /* The entries before the last only lead to the next one. */
    let leading = (~declared, inner) =>
      fmt("{module J%s%s }", is(declared), inner);
    let name = (first, i) => i == 0 ? first : first ++ Int.to_string(i);
    let at = (i, t) =>
      switch (entry) {
      | Whole => fmt("R(%s)", t)
      | TupleEntry => fmt("R(%s)..%s", t, name("slot", i))
      | SignatureEntry => fmt("R(%s)..%s", t, name("Slot", i))
      | AppliedEntry => fmt("R..%s(%s)", name("Slot", i), t)
      };
    /* Inside its own definition an entry has the same spelling. */
    let last =
      level(
        ~declared=true,
        ~back="[" ++ at(0, "a") ++ "]",
        "a",
        snd(within(~declared=true, "a")),
      );
    let bodies =
      List.init(cycle, ~f=i =>
        i == cycle - 1 ? last : leading(~declared=true, at(i + 1, "a"))
      );
    let each = (~sep, define) =>
      String.concat(~sep, List.mapi(bodies, ~f=define));
    let define = (head, i, body) => fmt("%s=%s", name(head, i), body);
    let definition =
      switch (entry) {
      | Whole => "type R(a)=" ++ last
      | TupleEntry => fmt("type R(a)=(%s)", each(~sep=", ", define("slot")))
      | SignatureEntry =>
        fmt("type R(a)={%s }", each(~sep="; ", define("type Slot")))
      | AppliedEntry =>
        let define = (i, body) =>
          fmt("type %s(a)=%s", name("Slot", i), body);
        fmt("type R={%s }", each(~sep="; ", define));
      };
    let nested = (t, n) => Fn.apply_n_times(~n, at(0), t);
    let rec spelled = (~declared, ~argument, n, inner) =>
      if (n == 0) {
        inner;
      } else {
        let t = nested(argument, n - 1);
        level(
          ~declared,
          ~back=declared ? "[" ++ at(0, t) ++ "]" : "[]",
          t,
          spelled(~declared, ~argument, n - 1, inner),
        )
        |> Fn.apply_n_times(~n=cycle - 1, leading(~declared));
      };
    {
      definition: definition ++ " in ",
      at: t => nested(t, depth),
      spelled: (~declared, ~argument, inner) =>
        spelled(~declared, ~argument, depth, inner),
      way: String.concat(List.init(depth * cycle, ~f=_ => ".J")),
    };
  };
};

/* A space before a closing brace, as the reader of the menhir grammar
   takes three in a row for the end of a livelit's model.

   Write each step twice, once for Box's parameter and once for
   the implementing value. Only the type of I changes between the
   computed signature and the one written out. Even the recursive
   entries have a finite inhabitant because back can be empty. */
let computed_box = (~direct=false, ~argument, ~body, { steps, family }) => {
  let fmt = Printf.sprintf;
  let prefix = (~declared, t) =>
    List.foldi(
      steps,
      ~init=("", t),
      ~f=(i, (before, t), step) => {
        let (items, next) =
          signature_step(~declared, ~id=Int.to_string(i), step, t);
        (before ++ items, next);
      },
    );
  let around = (~declared, t) =>
    List.foldi(steps, ~init=t, ~f=(i, t, step) =>
      around(~declared, ~id=Int.to_string(i), step, t)
    );
  let { definition, at, spelled, way } = instance_of(family);
  let spelled = (~declared, ~argument, inner) =>
    spelled(
      ~declared,
      ~argument=around(~declared=true, argument),
      around(~declared, inner),
    );
  let (declared, computed) = prefix(~declared=true, "s");
  let (supplied, _) = prefix(~declared=false, argument);
  let view =
    direct ? spelled(~declared=true, ~argument="s", "s") : at(computed);
  let dependent = List.count(steps, ~f=step => Poly.(step == DependentMember));
  {
    intro:
      definition ++ fmt("type Box(s)={%smodule I:%s } in ", declared, view),
    view: fmt("Box(%s)", argument),
    impl:
      switch (family) {
      | Some(Shifts(_)) => None
      | Some(Wraps(_))
      | None =>
        Some(
          fmt(
            "{%smodule I=%s }",
            supplied,
            spelled(~declared=false, ~argument, body),
          ),
        )
      },
    suffix: ".I" ++ way ++ String.concat(List.init(dependent, ~f=_ => ".L")),
    hides_beside: dependent > 0,
    written: leaf =>
      fmt(
        "{%smodule I:%s }",
        fst(prefix(~declared=true, argument)),
        spelled(~declared=true, ~argument, leaf),
      ),
  };
};
let box = (~argument, ~body, path) => {
  let b =
    computed_box(
      ~argument,
      ~body,
      {
        steps: [path],
        family: None,
      },
    );
  (
    b.intro,
    b.view,
    Option.value_exn(
      ~message="a route without a family has a module",
      b.impl,
    ),
    b.suffix,
  );
};

let route_aims = (~finite, ~minimum) => {
  let paths = List.map(box_paths, ~f=snd);
  let others =
    ["1 signature step", "2 signature steps", "3 signature steps"]
    @ (finite ? [] : [is_shifting])
    @ List.map(entries, ~f=snd)
    @ [is_computed_inside, is_nested, is_deep, is_mutual];
  List.map(paths @ others, ~f=what =>
    (what, QuickAndSlow.aim(~minimum, what))
  );
};
let drawn = (aims, route) => {
  let names = describe(route);
  List.filter_map(aims, ~f=((name, goal)) =>
    Option.some_if(List.mem(names, name, ~equal=String.equal), goal)
  );
};

/* The forms that revealed bugs in signatures also occur outside Box.
   Draw the same families for the static observations and for the stepper.
   A negative example comes with its well-typed client, keeping the same
   declarations and changing the disputed use. */
module SignaturePrograms = {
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
  let accept = source => {
    source,
    client: source,
    observation: Accept,
  };
  let dispute = (ty, source, client) => {
    source,
    observation: Mismatch(ty),
    client,
  };

  let examples = (int_, n, inner, name) => {
    let fmt = Printf.sprintf;
    let literal = Int.to_string(n);
    let (rep, x, read) =
      int_
        ? ("Int", literal, "z + 1") : ("Bool", "true", "if z then 1 else 0");
    let h = "{type T;let x:T}";
    let body = fmt("{type T=%s;let x=%s}", rep, x);
    let named = "type H=" ++ h ++ " in ";
    let bind = (b: box) =>
      b.intro ++ fmt("module A:%s=%s in ", b.view, Option.value_exn(b.impl));
    let reseal = (b: box) => {
      let use = owner =>
        bind(b)
        ++ fmt(
             "module N:%s=A in let v:%s%s.T=N%s.x in 1",
             b.view,
             owner,
             b.suffix,
             b.suffix,
           );
      dispute("N" ++ b.suffix ++ ".T", use("A"), use("N"));
    };
    let share = (b: box) => {
      let t = "A" ++ b.suffix ++ ".T";
      let view = b.written(fmt("{type T=%s;let x:%s}", t, t));
      accept(bind(b) ++ fmt("let f:%s -> Int=fun _ -> 1 in f(A)", view));
    };
    let supply = (b: box, value) => {
      let t = "M" ++ b.suffix ++ ".T";
      let (intro, m, input, use, finish) =
        switch (b.impl) {
        | Some(m) => (b.intro, m, value, read, "")
        | None => (
            b.intro ++ fmt("let f=fun (a:%s) -> ", b.view),
            "a",
            "a" ++ b.suffix ++ ".x",
            literal,
            " in 0",
          )
        };
      let with_x = x =>
        intro
        ++ fmt(
             "module B:{module M:%s;let y:%s;let run:%s -> Int}={module M=%s;let y=%s;let run(z)=%s} in B.run(B.y)",
             b.view,
             t,
             t,
             m,
             x,
             use,
           )
        ++ finish;
      dispute("String", with_x("\"bad\""), with_x(input));
    };

    let sibling = (step, alias) => {
      let b =
        computed_box(
          ~argument=alias ? "H" : h,
          ~body,
          {
            steps: [step],
            family: None,
          },
        );
      {
        ...b,
        intro: (alias ? named : "") ++ b.intro,
      };
    };
    let by_name = sibling(Alias, true);
    let tuple = sibling(Field, true);
    let call = arg =>
      bind(by_name)
      ++ fmt(
           "let f=fun (m:%s) -> ({type R=Int;let v=1}:{type R;let v:R}) in let p=f(%s) in let q=f(%s) in let v:p.R=q.v in 0",
           by_name.view,
           arg,
           arg,
         );

    /* The recursive binder is on the tuple or signature itself.
       No type argument supplies the entry or carries its binder. */
    let mutual = (~tuple, length): box => {
      let key = i => (tuple ? "slot" : "Slot") ++ Int.to_string(i);
      let at = i => "R.." ++ key(i);
      let child = (~is, next) => fmt("{module Next%s%s }", is, next);
      let wrap = (~is, t) => Fn.apply_n_times(~n=length - 1, child(~is), t);
      let leaf = t =>
        fmt(
          "%s;let back:[%s]}",
          String.chop_suffix_exn(t, ~suffix="}"),
          at(0),
        );
      let items =
        List.init(
          length,
          ~f=i => {
            let next =
              i == length - 1 ? leaf(h) : child(~is=":", at(i + 1));
            (tuple ? "" : "type ") ++ key(i) ++ "=" ++ next;
          },
        );
      let def =
        tuple
          ? "(" ++ String.concat(~sep=",", items) ++ ")"
          : "{" ++ String.concat(~sep=";", items) ++ " }";
      {
        intro: "type R=" ++ def ++ " in ",
        view: at(0),
        impl:
          Some(
            wrap(~is="=", fmt("{type T=%s;let x=%s;let back=[]}", rep, x)),
          ),
        suffix: String.concat(List.init(length - 1, ~f=_ => ".Next")),
        hides_beside: false,
        written: t => wrap(~is=":", leaf(t)),
      };
    };
    let pair = mutual(~tuple=true, 2);
    let three = mutual(~tuple=false, 3);

    /* With each call one more argument reaches the first position.
       There is no finite inhabitant, so check the client under a binder. */
    let shifts = (two): box => {
      let next = two ? "R(H,H)" : "R(H)";
      let level = (head, tail) =>
        fmt("{module I:%s;module Next:%s }", head, tail);
      let depth = two ? 2 : 1;
      {
        intro:
          named
          ++ (two ? "type R(a,b)=" : "type R(a)=")
          ++ level("a", two ? "R(b,H)" : next)
          ++ " in ",
        view: two ? "R({},{})" : "R({})",
        impl: None,
        suffix: String.concat(List.init(depth, ~f=_ => ".Next")) ++ ".I",
        hides_beside: false,
        written: t =>
          Fn.apply_n_times(~n=depth, level("{}"), level(t, next)),
      };
    };
    let r = shifts(true);
    let under = rest =>
      r.intro ++ fmt("let f=fun (a:%s) -> %s in 0", r.view, rest);
    let fresh = owner =>
      under(
        fmt(
          "module N:%s=a in let v:%s%s.T=N%s.x in 0",
          r.view,
          owner,
          r.suffix,
          r.suffix,
        ),
      );

    /* R({},R(H,{})) has a finite spine even with a recursive back edge. */
    let chain = (depth): box => {
      let rec at = n => n == 0 ? "R(H,{})" : "R({}," ++ at(n - 1) ++ ")";
      let rec go = (~declared, t, n) => {
        let first = n == 0 ? t : "{}";
        let next = n == 0 ? "{}" : go(~declared, t, n - 1);
        declared
          ? fmt(
              "{module I:%s;module Next:%s;let xs:[%s]}",
              first,
              next,
              at(n),
            )
          : fmt("{module I=%s;module Next=%s;let xs=[]}", first, next);
      };
      {
        intro:
          named ++ "type R(a,b)={module I:a;module Next:b;let xs:[R(a,b)]} in ",
        view: at(depth),
        impl: Some(go(~declared=false, body, depth)),
        suffix: String.concat(List.init(depth, ~f=_ => ".Next")) ++ ".I",
        hides_beside: false,
        written: t => go(~declared=true, t, depth),
      };
    };

    let independent =
      fmt(
        "type S={module K:{type U;type R={type W=U;type T=%s} };module I:K.R} in ",
        rep,
      );
    let use = t => fmt("let v:%s=%s in v", t, x);
    let parameter = "fun (m:{type U}) -> ";
    let ignored = fmt("type Tag(a)=%s in ", rep) ++ parameter;
    let item = fmt("(%s:Tag(m.U))", x);
    let path = fmt("%s(%s).T", inner, name);
    let view = t => fmt("{module %s:{} -> {type T};let x:%s}", inner, t);
    let captures =
      fmt("{let %s={};let g=fun (v:%s) -> %s}", name, view(path), literal);
    let escape = t =>
      fmt(
        "type t'=%s in {let %s={};let g=fun (v:%s):%s -> %s}",
        t,
        name,
        view("t'"),
        view("t'"),
        literal,
      );
    let gap = indent => {
      let first = "let x = " ++ literal;
      let src =
        fmt(
          "{\n  let x =%s%s\n%s# c #\n%slet y = x + 1\n}",
          indent ? "\n    " : " ",
          literal,
          indent ? "    " : "  ",
          indent ? "    " : "  ",
        );
      {
        source: src,
        client: src,
        observation: Gap(first),
      };
    };
    [
      ("named sibling, wrong representation", supply(by_name, x)),
      (
        "a call bound between two scopes",
        {
          source: captures,
          client: captures,
          observation: Captured(path),
        },
      ),
      (
        "a call outside both scopes",
        {
          source: escape(path),
          client: escape(rep),
          observation: Unbound(inner, name),
        },
      ),
      ("a comment between members", gap(false)),
      ("a comment below a continued member", gap(true)),
      (
        "tuple field, wrong representation",
        supply(sibling(Field, false), x),
      ),
      ("recursive tuple, wrong representation", supply(pair, x)),
      ("recursive tuple, second seal", reseal(pair)),
      ("tuple field, sharing", share(tuple)),
      (
        "recursive signature, wrong representation",
        supply(mutual(~tuple=false, 2), x),
      ),
      ("recursive signature, second seal", reseal(three)),
      ("recursive signature, sharing", share(three)),
      (
        "a value read through mutually recursive type members",
        {
          let (signature, impl) = linked_types(rep, x);
          accept(
            fmt(
              "module A : %s = %s in let z : A.T = A.a in %s",
              signature,
              impl,
              read,
            ),
          );
        },
      ),
      (
        "sum through a recursive submodule",
        accept(
          fmt(
            "type R={type T;module Next:R;type U=+ Nil + Cons(T,Next.U);let u:U} in fun (m:R) -> case m.u | m.Nil => 0 | m.Cons(_,_) => %s end",
            literal,
          ),
        ),
      ),
      (
        "independent member through a module",
        accept(
          independent
          ++ fmt(
               "module A:S={module K={type U=Bool;type R={type W=Bool;type T=%s} };module I={type W=Bool;type T=%s} } in ",
               rep,
               rep,
             )
          ++ use("A.I.T"),
        ),
      ),
      (
        "independent member through a signature",
        accept(independent ++ use("S..I..T")),
      ),
      (
        "override drops a hidden type",
        accept(parameter ++ fmt("((a=%s):((a=m.U) ... (a=%s)))", x, rep)),
      ),
      (
        "inline sibling, wrong representation",
        supply(sibling(Alias, false), x),
      ),
      ("sibling, second seal", reseal(by_name)),
      (
        "sibling, seal at each call",
        dispute("q.R", call("A:" ++ by_name.view), call("A")),
      ),
      ("sibling, sharing", share(by_name)),
      (
        "recursive projection drops its argument",
        accept("type F(a)={type T=[T]} in " ++ parameter ++ "([]:F(m.U)..T)"),
      ),
      ("argument changes, wrong representation", supply(shifts(false), x)),
      (
        "arguments shift, second seal",
        dispute("N" ++ r.suffix ++ ".T", fresh("a"), fresh("N")),
      ),
      (
        "arguments shift, sharing",
        accept(
          under(
            fmt(
              "let g:%s -> Int=fun _ -> 0 in g(a)",
              r.written("{type T=a" ++ r.suffix ++ ".T;let x:T}"),
            ),
          ),
        ),
      ),
      (
        "nested family, implementation",
        {
          let b = chain(1);
          accept(
            b.intro
            ++ fmt(
                 "module B:{module M:%s;let y:M%s.T}={module M=%s;let y=%s} in 0",
                 b.view,
                 b.suffix,
                 Option.value_exn(b.impl),
                 x,
               ),
          );
        },
      ),
      ("nested family, sharing", share(chain(2))),
      (
        "unused parameter in a list",
        accept(ignored ++ "[" ++ item ++ "," ++ x ++ "]"),
      ),
      (
        "unused parameter in a branch",
        accept(ignored ++ "if true then " ++ item ++ " else " ++ x),
      ),
    ];
  };
  /* A full draw visits every shape once. Sample a single shape at a
     time for the quick check so a new client adds no fixed cost to it. */
  let law = (name, holds) => {
    let count = 8;
    let aims =
      List.map(examples(true, 1, "f", "m"), ~f=((what, _)) =>
        (what, QuickAndSlow.aim(~minimum=count, what))
      );
    let gen = {
      open QCheck.Gen;
      let+ int_ = bool
      and+ n = int_range(1, 9)
      and+ inner = oneof_list(["f", "make", "pack"])
      and+ name = oneof_list(["m", "arg", "base"]);
      examples(int_, n, inner, name);
    };
    let single = {
      open QCheck.Gen;
      let* cases = gen;
      let+ example = oneof_list(cases);
      [example];
    };
    QuickAndSlow.law(
      ~quick=2,
      ~parts=count,
      ~count,
      ~aims=List.map(aims, ~f=snd),
      ~slow_cases=QCheck.make(gen),
      name,
      QCheck.make(single),
      cases => {
        List.iter(
          cases,
          ~f=((what, example)) => {
            holds(example);
            QuickAndSlow.reach(
              List.Assoc.find_exn(aims, what, ~equal=String.equal),
            );
          },
        );
        true;
      },
    );
  };
};

/* A complete client of a module with one hidden type. The selection
   and the annotation may take different paths to the same owner. The
   generator needs no casts through unknown to inhabit the type. */
let hidden_law = (~quick, ~count, ~parts=?, name, holds) => {
  let plain = QuickAndSlow.aim(~minimum=1, "recursive S..T");
  let inner = QuickAndSlow.aim(~minimum=1, "recursive S..P..T");
  let applied = QuickAndSlow.aim(~minimum=1, "recursive S..T(Int)");
  let both = QuickAndSlow.aim(~minimum=1, "recursive S..P..T(Int)");
  let wrapped = QuickAndSlow.aim(~minimum=1, "Box of a hidden signature");
  let named =
    QuickAndSlow.aim(~minimum=1, "Box of a hidden signature by name");
  let siblings = QuickAndSlow.aim(~minimum=1, "signature through a sibling");
  let routes = route_aims(~finite=false, ~minimum=0);
  let gen = st => {
    let fmt = Printf.sprintf;
    let (rep, value, read) =
      pick(
        [
          ("Int", "3", "n"),
          ("Bool", "true", "if n then 3 else 0"),
          ("(k=Int, b=Bool)", "(k=3,b=true)", "n.k"),
          ("Int -> Int", "(fun (z:Int) -> z + 3)", "n(0)"),
        ],
        st,
      );
    let (read, features) =
      if (percent(80, st)) {
        let nested = percent(50, st);
        let family = percent(50, st);
        let aim = family ? nested ? both : applied : nested ? inner : plain;
        (projected(~family, ~nested, read), [aim]);
      } else {
        (read, []);
      };
    let (head, use) = percent(40, st) ? ("T(a)", "T(Int)") : ("T", "T");
    let sig_ =
      fmt(
        "{ type %s; type V = [%s]; let x : %s; let read : %s -> Int }",
        head,
        use,
        use,
        use,
      );
    let body =
      fmt(
        "{ type %s = %s; type V = [%s]; let x = %s; let read(n : %s) = %s }",
        head,
        rep,
        rep,
        value,
        use,
        read,
      );
    let alias = percent(50, st);
    let (pre, view) =
      alias ? ("type H = " ++ sig_ ++ " in ", "H") : ("", sig_);
    let (decl, m, features, finish) =
      if (percent(60, st)) {
        let route =
          percent(30, st)
            ? {
              steps: [gen_box(st)],
              family: None,
            }
            : gen_route(st);
        let b = computed_box(~argument=view, ~body, route);
        let features = [wrapped, ...drawn(routes, route) @ features];
        let features = alias ? [named, ...features] : features;
        let (intro, finish) =
          switch (b.impl) {
          | Some(impl) => (
              fmt("module A : %s = %s in ", b.view, impl),
              Fn.id,
            )
          /* A changing family has no finite inhabitant. The client
             runs under a binder. Consume its result while all its
             owners are in scope, including a local maker of modules. */
          | None => (
              fmt("fun (a:%s) -> module A=a in ", b.view),
              (use => "let _=(" ++ use ++ ") in 0"),
            )
          };
        (
          b.intro ++ intro,
          "A" ++ b.suffix,
          Poly.(route.steps == [Direct])
            ? features : [siblings, ...features],
          finish,
        );
      } else if (percent(50, st)) {
        (fmt("module A : %s = %s in ", view, body), "A", features, Fn.id);
      } else {
        (
          fmt(
            "module A : { module B : %s } = { module B = %s } in ",
            view,
            body,
          ),
          "A.B",
          features,
          Fn.id,
        );
      };
    /* Check the same clients at applications. The expression and its
       annotation can choose the maker, its alias or the result's name.
       Neither a repeated call nor a second name is a fresh seal. */
    let (decl, m) =
      if (percent(35, st)) {
        let header =
          switch (pick([`Long, `ShortLet, `ShortModule], st)) {
          | `Long =>
            fmt(
              "let make: poly k -> %s -> %s = typfun k -> fun arg -> ",
              view,
              view,
            )
          | `ShortLet => fmt("let make@<k>(arg:%s):%s = ", view, view)
          | `ShortModule => fmt("module make@<k>(Arg:%s):%s = ", view, view)
          };
        let maker = header ++ body ++ " in let f=make in ";
        let arg = percent(50, st) ? m : fmt("f@<Int>(%s)", m);
        (decl ++ maker, fmt("make@<Int>(%s)", arg));
      } else {
        (decl, m);
      };
    let names = fmt("module N = %s in ", m);
    let which = () => pick([m, "N"], st);
    let x = which() ++ ".x";
    let ty = which() ++ "." ++ use;
    let at = (e, t) => fmt("(%s : %s)", e, t);
    let v =
      pick(
        [x, at(x, ty), fmt("(if true then %s else %s.x)", x, which())],
        st,
      );
    let client =
      pick(
        [
          which(),
          v,
          "[" ++ v ++ "]",
          at("[" ++ v ++ "]", which() ++ ".V"),
          fmt("%s.read(%s)", which(), v),
          fmt("let y : %s = %s in %s.read(y)", ty, v, which()),
          fmt("(fun (p : %s) -> p.read(p.x))(N)", view),
          fmt("module C : %s = N in C.read(C.x)", view),
        ],
        st,
      );
    (pre ++ decl ++ names ++ finish(client), features);
  };
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~parts?,
    ~aims=[
      plain,
      inner,
      applied,
      both,
      wrapped,
      named,
      siblings,
      ...List.map(routes, ~f=snd),
    ],
    name,
    QCheck.make(~print=fst, gen),
    ((src, features)) => {
      let ok = holds(src);
      List.iter(features, ~f=QuickAndSlow.reach);
      ok;
    },
  );
};

let has = (is_one: Exp.term => bool, exp: Exp.t): bool => {
  let found = ref(false);
  let f_exp = (continue, e: Exp.t) => {
    if (is_one(e.term)) {
      found := true;
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  found^;
};
let has_quotation =
  has(
    fun
    | DrvQuote(_) => true
    /* Derivation types alone do not require quotation syntax. */
    | _ => false,
  );
let has_empty_case =
  has(
    fun
    | Match(_, []) => true
    /* No other form is a `case`. */
    | _ => false,
  );
let has_theorem =
  has(
    fun
    | Theorem(_) => true
    /* Only a theorem names a fact. */
    | _ => false,
  );
let has_test =
  has(
    fun
    | Test(_)
    | HintedTest(_) => true
    /* No other form is a test. */
    | _ => false,
  );

let has_module =
  has(
    fun
    | Module(_)
    | ModuleExp(_) => true
    /* A module comes from no other form. */
    | _ => false,
  );

let error_count = info_map => List.length(Statics.Map.error_ids(info_map));

let ends = (elab: Exp.t): bool =>
  switch (
    Evaluator.evaluate_and_limit(
      ~env=Builtins.env_init,
      ~step_limit=20_000,
      elab,
    )
  ) {
  | LimitedCompleted(_) => true
  | StepLimitExceeded
  | exception _ => false
  };

/* A vacant argument or the tuple it belongs to makes sense only in
   its application. In particular it cannot replace that application. */
let has_vacant_slot = (e: Exp.t) =>
  switch (e.term) {
  | Tuple(args) =>
    List.exists(args, ~f=arg => Exp.is_deferral(TupleEntry.value(arg)))
  | _ => Exp.is_deferral(e)
  };

/* What can be written in place of `e` and is smaller: an expression that is
   directly in it, the same with one entry less, or a literal of its type */
let smaller = (info_map: Statics.Map.t, e: Exp.t): list(Exp.t) => {
  let parts = ref([]);
  let f_exp = (continue, part: Exp.t) =>
    if (phys_equal(part, e)) {
      continue(part);
    } else {
      if (!has_vacant_slot(part)) {
        parts := [part, ...parts^];
      };
      part;
    };
  ignore(Exp.map_term(~f_exp, e));
  let without_one = (entries, term: list(_) => Exp.term) =>
    List.mapi(entries, ~f=(i, _) =>
      {
        ...e,
        term: term(List.filteri(entries, ~f=(j, _) => i != j)),
      }
    );
  let fewer =
    switch (e.term) {
    | Tuple([_, _, _, ..._] as entries) =>
      without_one(entries, entries => Tuple(entries))
    | ListLit((entries, t)) =>
      without_one(entries, entries => ListLit((entries, t)))
    | Module(items) => without_one(items, items => Module(items))
    | Match(scrutinee, [_, _, ..._] as rules) =>
      without_one(rules, rules => Match(scrutinee, rules))
    /* No other form is a list of parts that can be left out one by one. */
    | _ => []
    };
  let literal = (term: Exp.term) => [
    {
      ...e,
      term,
    },
  ];
  let ty =
    Statics.Map.lookup_exp(Exp.rep_id(e), info_map)
    |> Option.map(~f=(info: Statics.Info.exp) =>
         Typ.view(info.ctx, info.elab_syn_ty)
       );
  let literals =
    switch (e.term, ty) {
    | (Atom(_) | ListLit(([] | [_], _)), _) => []
    | (_, Some(Atom(Int))) => literal(Atom(Int(Bigint.of_int(1))))
    | (_, Some(Atom(Bool))) => literal(Atom(Bool(true)))
    | (_, Some(Atom(String))) => literal(Atom(String("s")))
    | (_, Some(Atom(Float))) => literal(Atom(Float(1.5)))
    | (_, Some(List(_))) =>
      literal(ListLit(([], Typ.fresh(Unknown(SynSwitch)))))
    /* A smaller part has to do for the other types. */
    | _ => []
    };
  List.rev(parts^) @ literals @ fewer;
};

/* QCheck shrinks outside its exception handler. If statics raised,
   keep only candidates on which it still raises. */
let shrink = (exp: Exp.t, yield) => {
  let checked = e =>
    Option.try_with(() => StandaloneProgram.statics_and_elab(e));
  let original = checked(exp);
  let info_map =
    Option.value_map(original, ~default=Statics.Map.empty, ~f=fst);
  let errors = error_count(info_map);
  /* A recursive call whose argument or condition is replaced may go on for
     ever, which is another failure than the one that is made smaller. */
  let may_not_end = Option.exists(original, ~f=((_, elab)) => !ends(elab));
  let is_as_good = shrunk =>
    switch (original, checked(shrunk)) {
    | (None, None) => true
    | (Some(_), Some((map, elab))) =>
      error_count(map) <= errors && (may_not_end || ends(elab))
    | (None, Some(_))
    | (Some(_), None) => false
    };
  let all = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    all := [e, ...all^];
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  List.iter(List.rev(all^), ~f=e =>
    List.iter(
      smaller(info_map, e),
      ~f=smaller => {
        let f_exp = (continue, e': Exp.t) =>
          phys_equal(e, e') ? smaller : continue(e');
        let shrunk = Exp.map_term(~f_exp, exp);
        if (is_as_good(shrunk)) {
          yield(shrunk);
        };
      },
    )
  );
};

let show =
  Fn.compose(
    Printer.of_segment(~holes="?"),
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=ExpToSegment.Settings.editable(~inline=false),
    ),
  );

let arb = (options: options): QCheck.arbitrary(Exp.t) =>
  QCheck.make(~print=show, ~shrink, QCheck.Gen.map(parse, gen(options)));
