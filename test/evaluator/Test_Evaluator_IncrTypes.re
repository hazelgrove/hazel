open Language;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch after each of a few
   edits in a row, with the cache going through all the runs, and with any
   probes in the first run and in the others. An edit is of a type (a type
   argument, an annotation, an ascription or an alias, also only from the name of
   a module's type to what that stands for), of a label, of a number,
   of the patterns: a name is erased, which leaves a hole, a hole is filled, or a
   number is changed,
   or of the definitions: one is renamed, added, deleted or swapped with the
   next. What it does not touch keeps its ids, as when a person edits. The
   programs are generated as text, well typed, small, and dense in the forms
   where a type reaches the result: type functions applied at several types,
   aliases, annotations that say less than is known (`?`), labels that an
   annotation gives to an expression without them, patterns of several names,
   recursive definitions, derivation terms that quote others, functions taken
   out of a list of labeled tuples, modules of which only a type is used,
   empty cases, cases with holes in their patterns, tests, and values that are
   thrown away. No binder shadows another, and a recursive call is on a smaller
   argument, so that every program terminates. A label can be written `_` or be
   a hole. The edit may well make the program ill typed. The law holds all the
   same. */

type ty =
  | Int
  | String
  | Bool
  /* the parameter of the enclosing type function */
  | Param
  | List(ty)
  | Pair(ty, ty)
  | Arrow(ty, ty)
  /* a labeled tuple, of one field or more. A label can also be `_`, for none,
     or `?`, a hole. */
  | Labeled(list((string, ty)))
  /* a quoted expression of the derivation language */
  | Quoted
  /* a sum type, always the same, that repeats a constructor */
  | Sum_type;

let rec show = (t: ty): string =>
  switch (t) {
  | Int => "Int"
  | String => "String"
  | Bool => "Bool"
  | Param => "a"
  | Quoted => "ALFAExp"
  | Sum_type => "(A + B + A(Int))"
  | List(t) => "[" ++ show(t) ++ "]"
  | Pair(t1, t2) => "(" ++ show(t1) ++ ", " ++ show(t2) ++ ")"
  | Arrow(t1, t2) => "(" ++ show(t1) ++ " -> " ++ show(t2) ++ ")"
  | Labeled(fields) =>
    let field = ((label, t)) => label ++ "=" ++ show(t);
    "(" ++ String.concat(~sep=", ", List.map(fields, ~f=field)) ++ ")";
  };

let rec instantiate = (arg: ty, t: ty): ty =>
  switch (t) {
  | Param => arg
  | Int
  | String
  | Bool
  | Quoted
  | Sum_type => t
  | List(t) => List(instantiate(arg, t))
  | Pair(t1, t2) => Pair(instantiate(arg, t1), instantiate(arg, t2))
  | Arrow(t1, t2) => Arrow(instantiate(arg, t1), instantiate(arg, t2))
  | Labeled(fields) =>
    Labeled(
      List.map(fields, ~f=((label, t)) => (label, instantiate(arg, t))),
    )
  };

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
  | (
      Int | String | Bool | List(_) | Pair(_) | Arrow(_) | Labeled(_) | Quoted |
      Sum_type,
      _,
    ) =>
    None
  };

type scope = {
  aliases: list((string, ty)),
  /* what can be read: variables, and also fields of them (`x.a`) and the
     recursive calls allowed (`f(n - 1)`) */
  vars: list((string, ty)),
  /* how many names were given to variables */
  names: int,
  type_functions: list((string, signature)),
};

let bind = (scope: scope, x: string, t: ty): scope => {
  let fields =
    switch (t) {
    | Labeled(fields) =>
      List.filter_map(fields, ~f=((label, t)) =>
        List.mem(["_", "?"], label, ~equal=String.equal)
          ? None : Some((x ++ "." ++ label, t))
      )
    | Int
    | String
    | Bool
    | Param
    | List(_)
    | Pair(_)
    | Arrow(_)
    | Quoted
    | Sum_type => []
    };
  {
    ...scope,
    vars: [(x, t), ...fields] @ scope.vars,
    names: scope.names + 1,
  };
};
/* A name not in scope, for a variable of type `t`. A derivation term can quote
   only a variable whose name starts with $. */
let fresh = (scope: scope, t: ty): string =>
  switch (t) {
  | Quoted => "$x" ++ Int.to_string(scope.names)
  | Int
  | String
  | Bool
  | Param
  | List(_)
  | Pair(_)
  | Arrow(_)
  | Labeled(_)
  | Sum_type => "x" ++ Int.to_string(scope.names)
  };

/* The generators take the random state last, as QCheck.Gen's do. */
let pick = QCheck.Gen.oneof_list;
let percent = (p, st) => QCheck.Gen.int_range(1, 100, st) <= p;

let rec gen_ty = (depth, st): ty =>
  if (depth == 0) {
    pick([Int, Int, String, Bool, Quoted, Sum_type], st);
  } else {
    let ty = () => gen_ty(depth - 1, st);
    switch (pick([`Base, `Base, `Base, `List, `Pair, `Arrow, `Labeled], st)) {
    | `Base => gen_ty(0, st)
    | `List => List(ty())
    | `Pair => Pair(ty(), ty())
    | `Arrow => Arrow(ty(), ty())
    | `Labeled =>
      Labeled(
        pick(
          [
            ["a"],
            ["a"],
            ["a", "b"],
            ["b", "a"],
            ["a", "b", "c"],
            ["?"],
            ["a", "?"],
            ["_", "b"],
          ],
          st,
        )
        |> List.map(~f=label => (label, ty())),
      )
    };
  };

/* `t` as an annotation: left open, or through an alias, sometimes */
let written = (scope, t: ty, st): string =>
  switch (List.filter(scope.aliases, ~f=((_, t')) => Poly.equal(t, t'))) {
  | _ when percent(10, st) => "?"
  | [_, ..._] as aliases when percent(60, st) => fst(pick(aliases, st))
  | _ => show(t)
  };

/* A pattern for some values of type `t`, which binds nothing */
let rec gen_pattern = (t: ty, st): string =>
  if (percent(40, st)) {
    pick(["?", "_"], st);
  } else {
    switch (t) {
    | Int => Int.to_string(QCheck.Gen.int_range(0, 9, st))
    | String => pick(["\"s\"", "\"t\""], st)
    | Bool => pick(["true", "false"], st)
    | Sum_type => "B"
    | List(t) =>
      switch (pick([`Empty, `One, `Cons], st)) {
      | `Empty => "[]"
      | `One => "[" ++ gen_pattern(t, st) ++ "]"
      | `Cons => gen_pattern(t, st) ++ "::" ++ pick(["?", "_"], st)
      }
    | Pair(t1, t2) =>
      Printf.sprintf("(%s, %s)", gen_pattern(t1, st), gen_pattern(t2, st))
    | Labeled(fields) =>
      let field = ((label, t)) => label ++ "=" ++ gen_pattern(t, st);
      "(" ++ String.concat(~sep=", ", List.map(fields, ~f=field)) ++ ")";
    /* These have no literals in patterns. */
    | Param
    | Arrow(_)
    | Quoted => pick(["?", "_"], st)
    };
  };

let rec gen_exp = (scope: scope, t: ty, depth: int, st): string => {
  let exp = (~scope=scope, t) => gen_exp(scope, t, depth - 1, st);
  let written = t => written(scope, t, st);
  let intro = () =>
    switch (t) {
    | Int => Int.to_string(QCheck.Gen.int_range(0, 9, st))
    | String => pick(["\"s\"", "\"t\""], st)
    | Bool => pick(["true", "false"], st)
    | Param => "?"
    | Sum_type => pick(["?", "B"], st)
    | Quoted =>
      let quotable =
        List.filter_map(scope.vars, ~f=((x, t)) =>
          Poly.equal(t, Quoted) && String.is_prefix(x, ~prefix="$")
            ? Some(x) : None
        );
      let operand = () =>
        List.is_empty(quotable) || percent(20, st)
          ? Int.to_string(QCheck.Gen.int_range(0, 9, st))
          : pick(quotable, st);
      Printf.sprintf("of_alfa_exp %s + %s end", operand(), operand());
    | List(t) => percent(70, st) ? "[" ++ exp(t) ++ "]" : "[]"
    | Pair(t1, t2) => Printf.sprintf("(%s, %s)", exp(t1), exp(t2))
    | Arrow(t1, t2) =>
      let x = fresh(scope, t1);
      let annotation = percent(50, st) ? " : " ++ written(t1) : "";
      if (percent(10, st)) {
        Printf.sprintf("(fun ?%s -> %s)", annotation, exp(t2));
      } else {
        let body = exp(~scope=bind(scope, x, t1), t2);
        Printf.sprintf("(fun %s%s -> %s)", x, annotation, body);
      };
    | Labeled(fields) =>
      let field = ((label, t)) => label ++ "=" ++ exp(t);
      "(" ++ String.concat(~sep=", ", List.map(fields, ~f=field)) ++ ")";
    };
  let vars = List.filter(scope.vars, ~f=((_, t')) => Poly.equal(t, t'));
  let type_functions =
    List.filter_map(scope.type_functions, ~f=((f, { args, result })) =>
      type_argument(result, t) |> Option.map(~f=arg => (f, args, arg))
    );
  if (!List.is_empty(vars) && percent(depth <= 0 ? 90 : 35, st)) {
    fst(pick(vars, st));
  } else if (depth <= 0) {
    intro();
  } else {
    switch (
      pick([`Intro, `Asc, `If, `Let, `Ap, `Case, `TypAp, `TypAp, `TypAp], st)
    ) {
    | `TypAp when !List.is_empty(type_functions) =>
      let (f, args, arg) = pick(type_functions, st);
      let args =
        List.map(args, ~f=t => "(" ++ exp(instantiate(arg, t)) ++ ")");
      Printf.sprintf("%s@<%s>%s", f, written(arg), String.concat(args));
    | `Intro
    | `TypAp => intro()
    | `Asc =>
      Printf.sprintf(
        "(%s : %s)",
        gen_for(scope, t, depth - 1, st),
        written(t),
      )
    | `If =>
      Printf.sprintf("(if %s then %s else %s)", exp(Bool), exp(t), exp(t))
    | `Let =>
      let t1 = gen_ty(1, st);
      let x = fresh(scope, t1);
      let body = exp(~scope=bind(scope, x, t1), t);
      Printf.sprintf(
        "(let %s : %s = %s in %s)",
        x,
        written(t1),
        gen_for(scope, t1, depth - 1, st),
        body,
      );
    | `Ap =>
      let t1 = gen_ty(1, st);
      let argument = gen_for(scope, t1, depth - 1, st);
      Printf.sprintf("%s(%s)", exp(Arrow(t1, t)), argument);
    | `Case =>
      let t1 = gen_ty(1, st);
      let x = fresh(scope, t1);
      let first =
        List.init(pick([0, 0, 1, 2], st), ~f=_ =>
          Printf.sprintf("| %s => %s ", gen_pattern(t1, st), exp(t))
        );
      let (last, body) =
        percent(20, st)
          ? (pick(["?", "_"], st), exp(t))
          : (x, exp(~scope=bind(scope, x, t1), t));
      Printf.sprintf(
        "(case %s %s| %s => %s end)",
        exp(t1),
        String.concat(first),
        last,
        body,
      );
    };
  };
}
/* An expression where `t` is expected, which gives it its labels if it has
   none or not all of them */
and gen_for = (scope, t, depth, st): string =>
  switch (t) {
  | Labeled([(_, t)]) when percent(60, st) => gen_exp(scope, t, depth, st)
  | Labeled([_, _, ..._] as fields) when percent(60, st) =>
    let field = ((label, t)) =>
      (percent(30, st) ? label ++ "=" : "") ++ gen_exp(scope, t, depth, st);
    "(" ++ String.concat(~sep=", ", List.map(fields, ~f=field)) ++ ")";
  | Labeled(_)
  | Int
  | String
  | Bool
  | Param
  | List(_)
  | Pair(_)
  | Arrow(_)
  | Quoted
  | Sum_type => gen_exp(scope, t, depth, st)
  };

/* `x` in a pattern, annotated with its type or not */
let gen_binder = (scope, (x, t), st): string =>
  percent(60, st) ? x ++ " : " ++ written(scope, t, st) : x;

/* A pattern of two variables, each annotated or both at once, with labels or
   without, and the type of what it is to match */
let gen_tuple_pattern = (scope, (x1, t1), (x2, t2), st): (string, ty) => {
  let whole = t => written(scope, t, st);
  switch (pick([`Each, `Whole, `Labels], st)) {
  | `Each =>
    let binder1 = gen_binder(scope, (x1, t1), st);
    let binder2 = gen_binder(scope, (x2, t2), st);
    (Printf.sprintf("(%s, %s)", binder1, binder2), Pair(t1, t2));
  | `Whole =>
    let t = Pair(t1, t2);
    (Printf.sprintf("(%s, %s) : %s", x1, x2, whole(t)), t);
  | `Labels =>
    let t = Labeled([("a", t1), ("b", t2)]);
    (Printf.sprintf("(a=%s, b=%s) : %s", x1, x2, whole(t)), t);
  };
};

/* Two names defined at once, in a tuple */
let gen_tuple_definition = (scope: scope, st): (scope, string) => {
  let t1 = gen_ty(1, st);
  let t2 = gen_ty(1, st);
  let x1 = fresh(scope, t1);
  let scope1 = bind(scope, x1, t1);
  let x2 = fresh(scope1, t2);
  let (pattern, t) = gen_tuple_pattern(scope, (x1, t1), (x2, t2), st);
  let definition = gen_for(scope, t, 3, st);
  (
    bind(scope1, x2, t2),
    Printf.sprintf("let %s = %s in", pattern, definition),
  );
};

/* One recursive function, or two that may call each other. A call is on a
   smaller argument, or on the same one from the second to the first. Past 2
   the recursion ends at once, so that a program takes few steps. */
let gen_recursive_definition = (scope: scope, st): (scope, string) => {
  let f1 = "x" ++ Int.to_string(scope.names);
  let n = f1 ++ "n";
  let call = (f, argument, t) => (f ++ "(" ++ argument ++ ")", t);
  /* After the definition, calls that recurse are read as often as `f` is. */
  let bind_function = (scope, f, t) => {
    let scope = bind(scope, f, Arrow(Int, t));
    {
      ...scope,
      vars: [call(f, "1", t), call(f, "2", t), ...scope.vars],
    };
  };
  /* `f1` is a name taken, though it is only read in the calls allowed. */
  let scope = {
    ...scope,
    names: scope.names + 1,
  };
  let gen_function = (calls, t) => {
    let inside = {
      ...scope,
      vars: calls @ [(n, Int), ...scope.vars],
    };
    Printf.sprintf(
      "fun %s -> if (%s < 1) || (%s > 2) then %s else %s",
      n,
      n,
      n,
      gen_exp(scope, t, 1, st),
      gen_exp(inside, t, 2, st),
    );
  };
  let t1 = gen_ty(1, st);
  let smaller = n ++ " - 1";
  if (percent(50, st)) {
    let binder = gen_binder(scope, (f1, Arrow(Int, t1)), st);
    let definition = gen_function([call(f1, smaller, t1)], t1);
    (
      bind_function(scope, f1, t1),
      Printf.sprintf("let %s = %s in", binder, definition),
    );
  } else {
    let t2 = percent(50, st) ? t1 : gen_ty(1, st);
    let f2 = f1 ++ "g";
    let (pattern, t) =
      gen_tuple_pattern(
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
      | Labeled(_)
      | Int
      | String
      | Bool
      | Param
      | List(_)
      | Pair(_)
      | Arrow(_)
      | Quoted
      | Sum_type => ("", "")
      };
    (
      bind_function(bind_function(scope, f1, t1), f2, t2),
      Printf.sprintf(
        "let %s = (%s%s, %s%s) in",
        pattern,
        label1,
        definition1,
        label2,
        definition2,
      ),
    );
  };
};

/* What a function gives that is taken out of a list of labeled tuples. It closes
   over the argument of the call that made the list. */
let gen_projected_definition = (scope: scope, st): (scope, string) => {
  let t = gen_ty(0, st);
  let made_from = percent(70, st) ? t : gen_ty(0, st);
  let argument = gen_ty(0, st);
  let x = fresh(scope, t);
  let n = x ++ "n";
  let inside = {
    ...scope,
    vars: [(n, made_from), ...scope.vars],
    names: scope.names + 1,
  };
  let made = gen_exp(inside, Arrow(argument, t), 1, st);
  (
    bind(scope, x, t),
    Printf.sprintf(
      "let %s = case (fun %s -> [(a=%s)])(%s).a | [%sf] => %sf(%s) | _ => ? end in",
      x,
      n,
      made,
      gen_exp(scope, made_from, 0, st),
      x,
      x,
      gen_exp(scope, argument, 0, st),
    ),
  );
};

/* `let _ = e`, mostly with `e` a variable in scope: something that is read, but
   that no result shows */
let gen_thrown_away = (scope: scope, st): string => {
  let t =
    List.is_empty(scope.vars) ? gen_ty(1, st) : snd(pick(scope.vars, st));
  Printf.sprintf(
    "let %s = %s",
    pick(["_", "?"], st),
    gen_exp(scope, t, 0, st),
  );
};

/* A module. Either it has a type, which an ascription after it uses, and then
   its value is mostly not read; or it throws a value away, and its other value
   can be read. In both, a probe captures a variable that the expression as
   evaluated does not have. */
let gen_module_definition = (scope: scope, st): (scope, string) => {
  let t = gen_ty(1, st);
  let value = gen_for(scope, t, 1, st);
  let name = "M" ++ Int.to_string(scope.names);
  let scope = {
    ...scope,
    names: scope.names + 1,
  };
  let read = {
    ...scope,
    vars: [(name ++ ".a", t), ...scope.vars],
  };
  if (percent(50, st)) {
    let t2 = gen_ty(QCheck.Gen.int_range(0, 1, st), st);
    let alias = name ++ ".T";
    let scope = percent(20, st) ? read : scope;
    let scope = {
      ...scope,
      aliases: [(alias, t2), ...scope.aliases],
    };
    let x = fresh(scope, t2);
    let ascribed =
      Printf.sprintf("(%s : %s)", gen_exp(scope, t2, 1, st), alias);
    (
      bind(scope, x, t2),
      Printf.sprintf(
        "module %s = { let a = %s; type T = %s } in\nlet %s = %s in",
        name,
        value,
        show(t2),
        x,
        ascribed,
      ),
    );
  } else {
    (
      read,
      Printf.sprintf(
        "module %s = { %s; let a = %s } in",
        name,
        gen_thrown_away(scope, st),
        value,
      ),
    );
  };
};

let has_quotable = (scope: scope): bool =>
  List.exists(scope.vars, ~f=((_, t)) => Poly.equal(t, Quoted));

/* A function of any type in a tuple of one label, with the quantifier and
   perhaps the label left out, and a use of it at a type */
let gen_labeled_function = (scope: scope, st): (scope, string) => {
  let { args, result } = pick(signatures, st);
  let t = List.fold_right(args, ~init=result, ~f=(t1, t2) => Arrow(t1, t2));
  let at = instantiate(pick([Int, String, Bool], st), t);
  let x = fresh(scope, at);
  let body = gen_exp(scope, t, 2, st);
  (
    bind(scope, x, at),
    Printf.sprintf(
      "let p%s : (l=%s) = %s in\nlet %s : %s = p%s.l in",
      x,
      show(t),
      percent(70, st) ? body : "(l=" ++ body ++ ")",
      x,
      show(at),
      x,
    ),
  );
};

/* A definition, and the scope after it */
let gen_definition = (scope: scope, st): (scope, string) =>
  if (percent(10, st)) {
    (scope, "let _ : Void -> Int = fun v -> case v end in");
  } else if (percent(20, st)) {
    gen_module_definition(scope, st);
  } else if (percent(15, st)) {
    gen_projected_definition(scope, st);
  } else if (percent(10, st)) {
    (scope, gen_thrown_away(scope, st) ++ " in");
  } else if (percent(10, st)) {
    gen_labeled_function(scope, st);
  } else if (percent(25, st)) {
    gen_recursive_definition(scope, st);
  } else if (percent(20, st)) {
    gen_tuple_definition(scope, st);
  } else if (percent(has_quotable(scope) ? 50 : 20, st)) {
    /* Often enough that one quotes another */
    let x = fresh(scope, Quoted);
    let definition = gen_exp(scope, Quoted, 1, st);
    (
      bind(scope, x, Quoted),
      Printf.sprintf(
        "let %s = %s in",
        gen_binder(scope, (x, Quoted), st),
        definition,
      ),
    );
  } else if (List.is_empty(scope.type_functions) || percent(40, st)) {
    let { args, result } as signature = pick(signatures, st);
    let t =
      List.fold_right(args, ~init=result, ~f=(t1, t2) => Arrow(t1, t2));
    let f = "f" ++ Int.to_string(List.length(scope.type_functions));
    let body = gen_exp(scope, t, 3, st);
    (
      {
        ...scope,
        type_functions: [(f, signature), ...scope.type_functions],
      },
      switch (QCheck.Gen.int_range(0, 9, st)) {
      | 0
      | 1
      | 2 =>
        Printf.sprintf("let %s = typfun a -> (%s : %s) in", f, body, show(t))
      /* The quantifiers are left out, and statics puts them in. */
      | 3
      | 4
      | 5
      | 6 => Printf.sprintf("let %s : %s = %s in", f, show(t), body)
      | _ =>
        Printf.sprintf(
          "let %s : poly a -> %s = typfun a -> %s in",
          f,
          show(t),
          body,
        )
      },
    );
  } else {
    let t = gen_ty(2, st);
    let x = fresh(scope, t);
    let annotation = percent(60, st) ? " : " ++ written(scope, t, st) : "";
    let body = gen_for(scope, t, 3, st);
    (
      bind(scope, x, t),
      Printf.sprintf("let %s%s = %s in", x, annotation, body),
    );
  };

let gen_program = (st): string => {
  let aliases =
    List.init(QCheck.Gen.int_range(0, 2, st), ~f=i =>
      ("T" ++ Int.to_string(i), gen_ty(1, st))
    );
  let (scope, definitions) =
    List.init(QCheck.Gen.int_range(1, 5, st), ~f=Fn.id)
    |> List.fold_map(
         ~init={
           aliases,
           vars: [],
           names: 0,
           type_functions: [],
         },
         ~f=(scope, _) =>
         gen_definition(scope, st)
       );
  /* A test can run once or once per call, even when the result itself
     is unchanged by an edit. */
  let tests =
    List.init(
      pick([0, 0, 1, 2], st),
      ~f=_ => {
        let number = () => gen_exp(scope, Int, 1, st);
        let hint = pick(["", "hint \"a\" ", "hint \"b\" "], st);
        let test = x => hint ++ "test " ++ x ++ " == " ++ number() ++ " end";
        percent(50, st)
          ? test(number()) ++ ";"
          : Printf.sprintf(
              "let _ = map([%s, %s], fun n -> %s) in",
              number(),
              number(),
              test("n"),
            );
      },
    );
  List.map(aliases, ~f=((name, t)) =>
    Printf.sprintf("type %s = %s in", name, show(t))
  )
  @ definitions
  @ tests
  /* The result shows an expression, and all that was defined. */
  @ [
    Printf.sprintf(
      "(%s)",
      [
        gen_exp(scope, gen_ty(1, st), 3, st),
        ...List.map(scope.vars, ~f=fst),
      ]
      |> String.concat(~sep=", "),
    ),
  ]
  |> String.concat(~sep="\n");
};

/* The fast parser has no derivation terms and no names with $, and the other
   parser is slow. So for the fast one a quotation is written as a call, which
   here becomes the quotation, and $ is written d. */
let without_quotations = (src: string): string =>
  src
  |> Str.global_replace(
       Str.regexp({|of_alfa_exp \([^ ]+\) \+ \([^ ]+\) end|}),
       {|of_alfa_exp(\1, \2)|},
     )
  |> String.tr(~target='$', ~replacement='d');
let with_quotations = (exp: Exp.t): Exp.t => {
  let operand = (e: Exp.t): Drv.Exp.t =>
    switch (e.term) {
    | Var(x) => IdTagged.fresh(Quote(x): Drv.Exp.term)
    | Atom(Int(n)) => IdTagged.fresh(NumLit(n): Drv.Exp.term)
    /* gen_exp writes only these two, so any other form means that a
       quotation was not read as meant. */
    | _ => failwith("not an operand of a quotation: " ++ Exp.show(e))
    };
  Exp.map_term(
    ~f_typ=
      (continue, t) =>
        switch (t.term) {
        | Var(x) when TyVar.equal(x, TyVar.of_written("ALFAExp")) => {
            ...t,
            term: DrvQuoteTy(Exp),
          }
        /* Only this name stands for something else, whatever forms there
           are. */
        | _ => continue(t)
        },
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Ap(
            _,
            { term: Var("of_alfa_exp"), _ },
            { term: Tuple([Unlabeled(a), Unlabeled(b)]), _ },
          ) =>
          let sum: Drv.Exp.term = BinOp(Plus, operand(a), operand(b));
          {
            ...e,
            term: DrvQuote(Exp(IdTagged.fresh(sum)), Exp),
          };
        | Var("of_alfa_exp") => failwith("a quotation not read as a call")
        /* Only this call stands for something else, whatever forms there
           are. */
        | _ => continue(e)
        },
    exp,
  );
};

let parse = (src: string): Exp.t =>
  switch (FastParse.of_text(~root=Exp, without_quotations(src))) {
  | Some(segment) => with_quotations(MakeTerm.go(segment).term)
  /* It does not know every form, such as `fun x : (a=Int) -> x`. */
  | None => Test_Evaluator_Prelude.parse_exp(src)
  };

/* An edit of a type: what is written in its place, a change of the labels
   of its fields, or one of the entries of a sum that only shows */
type change =
  | Write(string)
  | Add_labels
  | Drop_labels
  | Rename_labels
  | Reverse_fields
  | Reverse_entries
  | Change_repeated;

let show_change =
  fun
  | Write(t) => "replaced by " ++ t
  | Add_labels => "given labels"
  | Drop_labels => "without its labels"
  | Rename_labels => "with other labels"
  | Reverse_fields => "with its fields reversed"
  | Reverse_entries => "with its entries reversed"
  | Change_repeated => "with a repeated constructor changed";

let written_changes =
  List.map(
    ~f=t => Write(t),
    [
      "Int",
      "String",
      "Bool",
      "?",
      "a",
      "[Int]",
      "Int -> Int",
      "(String, Int)",
      "(a=Int)",
      "(b=Int, a=String)",
    ],
  );

let label_changes = [Add_labels, Drop_labels, Rename_labels, Reverse_fields];

let sum_changes = [Reverse_entries, Change_repeated];

/* `t` changed, if this is a change of it. What is not written anew keeps its
   ids. */
let apply_change = (change: change, t: Typ.t): option(Typ.t) => {
  let fresh_label = IdTagged.FreshGrammar.Label.label;
  let labeled = (label, t: Typ.t): TupleEntry.t(Typ.t) =>
    Labeled(IdTagged.IdTag.fresh(), fresh_label(label), t);
  let fields =
    switch (t.term) {
    | Prod(ts) => ts
    /* Only a tuple has fields, whatever other types there are. */
    | _ => []
    };
  let entries =
    switch (t.term) {
    | Sum(entries) => entries
    /* Only a sum has entries, whatever other types there are. */
    | _ => []
    };
  let is_labeled = (entry: TupleEntry.t(Typ.t)) =>
    switch (entry) {
    | Labeled(_) => true
    | Unlabeled(_) => false
    };
  switch (change) {
  | Write(text) =>
    switch (parse("? : " ++ text).term) {
    | Asc(_, to_) =>
      Some({
        ...t,
        term: to_.term,
      })
    /* An ascription was written, so any other form means that the
       replacement does not parse. */
    | _ => failwith("not a type: " ++ text)
    }
  | Add_labels =>
    if (List.is_empty(fields)) {
      Some(Typ.fresh(Prod([labeled("a", t)])));
    } else if (List.exists(fields, ~f=is_labeled)) {
      None;
    } else {
      let names = ["a", "b", "c", "d"];
      List.length(fields) <= List.length(names)
        ? Some({
            ...t,
            term:
              Prod(
                List.map2_exn(
                  List.take(names, List.length(fields)),
                  List.map(fields, ~f=TupleEntry.value),
                  ~f=labeled,
                ),
              ),
          })
        : None;
    }
  | Drop_labels =>
    switch (fields) {
    | [Labeled(_, _, only)] => Some(only)
    | _ when List.exists(fields, ~f=is_labeled) =>
      let unlabeled = (entry): TupleEntry.t(Typ.t) =>
        Unlabeled(TupleEntry.value(entry));
      Some({
        ...t,
        term: Prod(List.map(fields, ~f=unlabeled)),
      });
    | _ => None
    }
  | Rename_labels =>
    let renamed = (entry: TupleEntry.t(Typ.t)): TupleEntry.t(Typ.t) =>
      switch (entry) {
      | Labeled(_, label, t) =>
        labeled(
          switch (Label.name(label)) {
          | Some("a")
          | None => "b"
          | Some(name) => "a" ++ name
          },
          t,
        )
      | Unlabeled(_) => entry
      };
    !List.exists(fields, ~f=is_labeled)
      ? None
      : Some({
          ...t,
          term: Prod(List.map(fields, ~f=renamed)),
        });
  | Reverse_fields =>
    List.length(fields) < 2
      ? None
      : Some({
          ...t,
          term: Prod(List.rev(fields)),
        })
  | Reverse_entries =>
    List.length(entries) < 2
      ? None
      : Some({
          ...t,
          term: Sum(List.rev(entries)),
        })
  | Change_repeated =>
    /* The last of several entries of one constructor, which has no meaning. */
    switch (List.rev(entries)) {
    | [Variant(name, ann, payload), ...earlier]
        when
          List.exists(
            earlier,
            ~f=
              fun
              | Variant(name', _, _) => Constructor.equal(name, name')
              | BadEntry(_) => false,
          ) =>
      let payload =
        Option.is_some(payload) ? None : Some(Typ.fresh(Atom(Bool)));
      Some({
        ...t,
        term:
          Sum(
            List.rev([
              ConstructorMap.Variant(name, ann, payload),
              ...earlier,
            ]),
          ),
      });
    | [Variant(_) | BadEntry(_), ..._]
    | [] => None
    }
  };
};

/* Which types an edit may be of: any, or the annotations of what the program
   defines. What reads a definition depends on its annotation, though the
   definition itself does not show it. */
type place =
  | Any_type
  | Annotation
  /* of a type application */
  | Type_argument;

/* `exp` with one of its types changed: of those that are in this place and
   that this is a change of, the one numbered `index`, modulo how many there
   are. If there are none, `exp` with any type replaced by `?`. */
let rec edit_type =
        (~index: int, ~change: change, ~place: place, exp: Exp.t): Exp.t => {
  let count = ref(0);
  let visit = (at: option(int)) => {
    count := 0;
    let f_typ = (continue, t: Typ.t) =>
      switch (apply_change(change, t)) {
      | None => continue(t)
      | Some(changed) =>
        let here = Option.equal(Int.equal, at, Some(count^));
        count := count^ + 1;
        here ? changed : continue(t);
      };
    let rec definitions = (e: Exp.t): Exp.t =>
      switch (e.term) {
      | Let(p, def, body) => {
          ...e,
          term:
            Let(TermBase.Pat.map_term(~f_typ, p), def, definitions(body)),
        }
      | TyAlias(p, t, body) => {
          ...e,
          term: TyAlias(p, t, definitions(body)),
        }
      | ModuleExp(p, def, body) => {
          ...e,
          term: ModuleExp(p, def, definitions(body)),
        }
      /* What follows the definitions is an expression, in any form. */
      | _ => e
      };
    switch (place) {
    | Any_type => TermBase.Exp.map_term(~f_typ, exp)
    | Annotation => definitions(exp)
    | Type_argument =>
      let f_exp = (continue, e: Exp.t): Exp.t => {
        let e: Exp.t = continue(e);
        switch (e.term) {
        | TypAp(f, t) => {
            ...e,
            term: TypAp(f, TermBase.Typ.map_term(~f_typ, t)),
          }
        /* No other form applies a type function. */
        | _ => e
        };
      };
      TermBase.Exp.map_term(~f_exp, exp);
    };
  };
  let unchanged = visit(None);
  if (count^ > 0) {
    visit(Some(index mod count^));
  } else {
    switch (change, place) {
    | (Write(_), Any_type) => unchanged
    | (
        Write(_) | Add_labels | Drop_labels | Rename_labels | Reverse_fields |
        Reverse_entries |
        Change_repeated,
        Any_type | Annotation | Type_argument,
      ) =>
      edit_type(~index, ~change=Write("?"), ~place=Any_type, exp)
    };
  };
};

/* `exp` with one of the types that name a module's, `M.T`, written out: the one
   numbered `index`, modulo how many there are. The program stays the same, but
   the expression no longer names M, which a probe there captures. */
let spell_out_type = (~index: int, exp: Exp.t): option(Exp.t) => {
  let types = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | ModuleExp({ term: Var(m), _ }, { term: Module(items), _ }, _) =>
      List.iter(items, ~f=(item: Mod.t) =>
        switch (item.term) {
        | ModType({ term: Var(name), _ }, t) =>
          types := [((m, TyVar.written(name)), t), ...types^]
        /* Only these give a type a name in a module, as the generator writes
           them. */
        | _ => ()
        }
      )
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  let count = ref(0);
  let visit = (at: option(int)) => {
    count := 0;
    let f_typ = (continue, t: Typ.t): Typ.t => {
      let meant =
        switch (t.term) {
        | ProdProjection({ term: Var(m), _ }, label) =>
          List.find_map(types^, ~f=(((m', name), t)) =>
            String.equal(TyVar.written(m), m')
            && Option.equal(String.equal, Label.name(label), Some(name))
              ? Some(t) : None
          )
        /* Every other type is no such name, though one may be in it. */
        | _ => None
        };
      switch (meant) {
      | None => continue(t)
      | Some({ term, _ }) =>
        let here = Option.equal(Int.equal, at, Some(count^));
        count := count^ + 1;
        here
          ? {
            ...t,
            term,
          }
          : t;
      };
    };
    Exp.map_term(~f_typ, exp);
  };
  ignore(visit(None));
  count^ > 0 ? Some(visit(Some(index mod count^))) : None;
};

/* `exp` with one of its numbers, in a derivation term or not, replaced by 10:
   the one numbered `index`, modulo how many there are. With `quoted`, it is
   one in a derivation term, if there is any. */
let rec edit_number = (~index: int, ~quoted: bool, exp: Exp.t): Exp.t => {
  let count = ref(0);
  let visit = (at: option(int)) => {
    count := 0;
    let is_edited = () => {
      let here = Option.equal(Int.equal, at, Some(count^));
      count := count^ + 1;
      here;
    };
    let ten = Bigint.of_int(10);
    let f_drv = (continue, e: Drv.Exp.t): Drv.Exp.t =>
      switch (e.term) {
      | NumLit(_) =>
        is_edited()
          ? {
            ...e,
            term: NumLit(ten),
          }
          : e
      /* The only form edited here is a number, whatever others there are. */
      | _ => continue(e)
      };
    let f_exp = (continue, e: Exp.t): Exp.t =>
      switch (e.term) {
      | Atom(Int(_)) =>
        !quoted && is_edited()
          ? {
            ...e,
            term: Atom(Int(ten)),
          }
          : e
      | DrvQuote(drv, sort) => {
          ...e,
          term: DrvQuote(Drv.Any.map_term(~f_exp=f_drv, drv), sort),
        }
      /* The only forms edited here are the numbers, whatever others there
         are. */
      | _ => continue(e)
      };
    TermBase.Exp.map_term(~f_exp, exp);
  };
  let unchanged = visit(None);
  if (count^ > 0) {
    visit(Some(index mod count^));
  } else if (quoted) {
    edit_number(~index, ~quoted=false, exp);
  } else {
    unchanged;
  };
};

/* What a label can be replaced by */
let written_labels: list(Label.term) = [
  Label("a"),
  Label("b"),
  ExplicitNonlabel,
  EmptyHole,
];

/* `exp` with one of its labels, in an expression, a pattern or a type or after
   a dot, replaced by `label`: the one numbered `index`, modulo how many there
   are, of those that are something else. If there are none, another edit. */
let edit_label = (~index: int, ~label: Label.term, exp: Exp.t): Exp.t => {
  let count = ref(0);
  let visit = (at: option(int)) => {
    count := 0;
    let f_label = (_, l: Label.t): Label.t =>
      if (Label.equal(l, Label.temp(label))) {
        l;
      } else {
        let here = Option.equal(Int.equal, at, Some(count^));
        count := count^ + 1;
        here
          ? {
            ...l,
            term: label,
          }
          : l;
      };
    TermBase.Exp.map_term(~f_label, exp);
  };
  ignore(visit(None));
  count^ > 0
    ? visit(Some(index mod count^))
    : edit_type(~index, ~change=Add_labels, ~place=Any_type, exp);
};

/* Edits of the definitions, each from a program to the edited program, or None
   if there is nothing in it to edit so. `index` tells which of the places it
   is, modulo how many there are. */

/* `exp` with one of the expressions that `change` applies to changed */
let change_one =
    (~index: int, change: Exp.t => option(Exp.t), exp: Exp.t): option(Exp.t) => {
  let count = ref(0);
  let visit = (at: option(int)) => {
    count := 0;
    let f_exp = (continue, e: Exp.t) =>
      switch (change(e)) {
      | None => continue(e)
      | Some(changed) =>
        let here = Option.equal(Int.equal, at, Some(count^));
        count := count^ + 1;
        here ? changed : continue(e);
      };
    Exp.map_term(~f_exp, exp);
  };
  ignore(visit(None));
  count^ > 0 ? Some(visit(Some(index mod count^))) : None;
};

/* The names of the variables that patterns in `exp` bind, each once */
let bound_names = (exp: Exp.t): list(string) => {
  let names = ref([]);
  let f_pat = (continue, p: Pat.t) => {
    switch (p.term) {
    | Var(x) when !List.mem(names^, x, ~equal=String.equal) =>
      names := [x, ...names^]
    /* Every other form binds through the variables in it, if at all. */
    | _ => ()
    };
    continue(p);
  };
  ignore(Exp.map_term(~f_pat, exp));
  List.rev(names^);
};

let nth_name = (~index: int, exp: Exp.t): option(string) =>
  switch (bound_names(exp)) {
  | [] => None
  | names => List.nth(names, index mod List.length(names))
  };

/* A variable renamed to a name that is new, with its uses, in quotations too,
   or only where it is bound. A program in which two variables have the name gets
   both renamed. */
let rename_variable = (~index: int, ~uses: bool, exp: Exp.t): option(Exp.t) =>
  nth_name(~index, exp)
  |> Option.map(~f=from => {
       let to_ = from ++ "r";
       let is = String.equal(from);
       let f_pat = (continue, p: Pat.t): Pat.t =>
         switch (p.term) {
         | Var(x) when is(x) => {
             ...p,
             term: Var(to_),
           }
         /* Only this name changes, whatever forms there are. */
         | _ => continue(p)
         };
       let f_drv = (continue, e: Drv.Exp.t): Drv.Exp.t =>
         switch (e.term) {
         | Quote(x) when uses && is(x) => {
             ...e,
             term: Quote(to_),
           }
         | _ => continue(e)
         };
       let f_exp = (continue, e: Exp.t): Exp.t =>
         switch (e.term) {
         | Var(x) when uses && is(x) => {
             ...e,
             term: Var(to_),
           }
         | DrvQuote(drv, sort) => {
             ...e,
             term: DrvQuote(Drv.Any.map_term(~f_exp=f_drv, drv), sort),
           }
         | _ => continue(e)
         };
       Exp.map_term(~f_pat, ~f_exp, exp);
     });

/* One of the patterns that `change` applies to changed, as change_one does with
   an expression */
let change_one_pattern =
    (~index: int, change: Pat.t => option(Pat.t), exp: Exp.t): option(Exp.t) => {
  let count = ref(0);
  let visit = (at: option(int)) => {
    count := 0;
    let f_pat = (continue, p: Pat.t) =>
      switch (change(p)) {
      | None => continue(p)
      | Some(changed) =>
        let here = Option.equal(Int.equal, at, Some(count^));
        count := count^ + 1;
        here ? changed : p;
      };
    Exp.map_term(~f_pat, exp);
  };
  ignore(visit(None));
  count^ > 0 ? Some(visit(Some(index mod count^))) : None;
};

/* The name of a variable is erased where it is bound, which leaves a hole. */
let erase_name = (~index: int, exp: Exp.t): option(Exp.t) =>
  change_one_pattern(
    ~index,
    p =>
      switch (p.term) {
      | Var(_) => Some(Pat.fresh(EmptyHole))
      /* Only a variable has a name. */
      | _ => None
      },
    exp,
  );

/* A hole in a pattern is filled with `_`, or with a name: one that the program
   reads and does not bind, as after erase_name, if there is one. */
let fill_hole = (~index: int, ~wild: bool, exp: Exp.t): option(Exp.t) => {
  let free =
    List.filter(Exp.free_vars(exp), ~f=x =>
      Option.is_none(Environment.lookup(Builtins.env_init, x))
    );
  let name =
    List.is_empty(free)
      ? "filled" : List.nth_exn(free, index mod List.length(free));
  change_one_pattern(
    ~index,
    p =>
      switch (p.term) {
      | EmptyHole => Some(Pat.fresh(wild ? Wild : Var(name)))
      /* Only a hole is filled. */
      | _ => None
      },
    exp,
  );
};

/* A number in a pattern becomes `n`, by which its branch may come to match a
   value that it did not, or no longer match one. Whether a hole in a branch
   before it decides anything depends on that. */
let edit_pattern_number = (~index: int, ~n: int, exp: Exp.t): option(Exp.t) =>
  change_one_pattern(
    ~index,
    p =>
      switch (p.term) {
      | Atom(Int(_)) =>
        Some({
          ...p,
          term: Atom(Int(Bigint.of_int(n))),
        })
      /* Only an int literal is edited. */
      | _ => None
      },
    exp,
  );

/* If `e` is a definition with what follows it: how to put something else after
   the definition, and what follows. */
let definition = (e: Exp.t): option((Exp.t => Exp.t, Exp.t)) => {
  let followed_by = (term: Exp.t => Exp.term, body) =>
    Some((
      body => {
        ...e,
        term: term(body),
      },
      body,
    ));
  switch (e.term) {
  | Let(p, def, body) => followed_by(body => Let(p, def, body), body)
  | TyAlias(p, t, body) => followed_by(body => TyAlias(p, t, body), body)
  | ModuleExp(p, def, body) =>
    followed_by(body => ModuleExp(p, def, body), body)
  /* The generated programs have no other definitions. */
  | _ => None
  };
};

/* A number defined after some definition, under a new name or, with `shadows`,
   under one that is already bound somewhere, which it then may shadow */
let add_definition = (~index: int, ~shadows: bool, exp: Exp.t): option(Exp.t) => {
  let name =
    (shadows ? nth_name(~index, exp) : None)
    |> Option.value(
         ~default=
           "n" ++ Int.to_string(List.length(bound_names(exp))) ++ "new",
       );
  let added = body =>
    Exp.fresh(
      Let(
        Pat.fresh(Var(name)),
        Exp.fresh(Atom(Int(Bigint.of_int(5)))),
        body,
      ),
    );
  change_one(
    ~index,
    e =>
      definition(e)
      |> Option.map(~f=((followed_by, body)) => followed_by(added(body))),
    exp,
  );
};

/* A definition is taken out, not what uses it. */
let delete_definition = (~index: int, exp: Exp.t): option(Exp.t) =>
  change_one(~index, e => definition(e) |> Option.map(~f=snd), exp);

/* Two definitions one after the other change places. */
let swap_definitions = (~index: int, exp: Exp.t): option(Exp.t) =>
  change_one(
    ~index,
    e =>
      switch (definition(e)) {
      | None => None
      | Some((first, body)) =>
        definition(body)
        |> Option.map(~f=((second, rest)) => second(first(rest)))
      },
    exp,
  );

/* A type function that is applied to a type and then to a value is applied to
   another type and a value of it. */
let apply_at_another_type = (~index: int, exp: Exp.t): option(Exp.t) => {
  let typ = (term: Typ.term, t: Typ.t): Typ.t => {
    ...t,
    term,
  };
  let (t', arg'): (Typ.term, Exp.term) =
    switch (index mod 3) {
    | 0 => (Atom(Int), Atom(Int(Bigint.of_int(10))))
    | 1 => (Atom(Bool), Atom(Bool(true)))
    | _ => (Atom(String), Atom(String("s")))
    };
  change_one(
    ~index=index / 3,
    (e: Exp.t) =>
      switch (e.term) {
      | Ap(dir, { term: TypAp(f, t), _ } as fn, arg) =>
        Some({
          ...e,
          term:
            Ap(
              dir,
              {
                ...fn,
                term: TypAp(f, typ(t', t)),
              },
              {
                ...arg,
                term: arg',
              },
            ),
        })
      /* Only such an application is edited, whatever forms there are. */
      | _ => None
      },
    exp,
  );
};

/* Where a probe of its own is: anywhere, or at a module or an ascription of a
   module's type, if there is one. There it captures more than the expression
   reads. */
type probed =
  | Anywhere
  | At_module;

/* Which probes a run has: the numbers of the expressions and patterns that
   have one of their own, modulo how many there are in that place, and whether
   all have one */
type probing = {
  all: bool,
  own: list((probed, int)),
};

let gen_probing = (st): probing => {
  all: percent(30, st),
  own:
    List.init(
      pick([0, 0, 1, 3], st),
      ~f=_ => {
        let place = pick([Anywhere, At_module], st);
        (place, QCheck.Gen.int_range(0, 999, st));
      },
    ),
};

let probes_of =
    (exp: Exp.t, { all, own }: probing): Test_Evaluator_Prelude.probes => {
  let ids = ref([]);
  let at_modules = ref([]);
  let _ =
    TermBase.Exp.map_term(
      ~f_exp=
        (continue, e) => {
          ids := [Exp.rep_id(e), ...ids^];
          switch (e.term) {
          | Module(_)
          | Asc(_, { term: ProdProjection(_), _ }) =>
            at_modules := [Exp.rep_id(e), ...at_modules^]
          /* Any other form is only among all of them. */
          | _ => ()
          };
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          ids := [Pat.rep_id(p), ...ids^];
          continue(p);
        },
      exp,
    );
  let nth = (ids, n) => List.nth_exn(ids, n mod List.length(ids));
  {
    all,
    own:
      List.map(own, ~f=((place, n)) =>
        switch (place, at_modules^) {
        | (At_module, [_, ..._] as at_modules) => nth(at_modules, n)
        | (At_module, [])
        | (Anywhere, _) => nth(ids^, n)
        }
      ),
  };
};

type edit =
  | Type(int, change, place)
  | Spell_out(int)
  /* and whether it is one in a derivation term */
  | Number(int, bool)
  | Label(int, Label.term)
  /* and whether its uses are renamed too */
  | Rename(int, bool)
  | Erase(int)
  /* and whether with `_` */
  | Fill(int, bool)
  /* and what it becomes */
  | Pattern_number(int, int)
  /* and whether it can shadow another */
  | Add(int, bool)
  | Delete(int)
  | Swap(int)
  | Apply(int);

/* An edit that does not apply leaves the program as it is, which is a run too:
   nothing changed, and all is in the cache. */
let apply_edit = (edit: edit, exp: Exp.t): Exp.t =>
  switch (edit) {
  | Type(index, change, place) => edit_type(~index, ~change, ~place, exp)
  | Spell_out(index) =>
    spell_out_type(~index, exp) |> Option.value(~default=exp)
  | Number(index, quoted) => edit_number(~index, ~quoted, exp)
  | Label(index, label) => edit_label(~index, ~label, exp)
  | Rename(index, uses) =>
    rename_variable(~index, ~uses, exp) |> Option.value(~default=exp)
  | Erase(index) => erase_name(~index, exp) |> Option.value(~default=exp)
  | Fill(index, wild) =>
    fill_hole(~index, ~wild, exp) |> Option.value(~default=exp)
  | Pattern_number(index, n) =>
    edit_pattern_number(~index, ~n, exp) |> Option.value(~default=exp)
  | Add(index, shadows) =>
    add_definition(~index, ~shadows, exp) |> Option.value(~default=exp)
  | Delete(index) =>
    delete_definition(~index, exp) |> Option.value(~default=exp)
  | Swap(index) =>
    swap_definitions(~index, exp) |> Option.value(~default=exp)
  | Apply(index) =>
    apply_at_another_type(~index, exp) |> Option.value(~default=exp)
  };

let show_edit =
  fun
  | Type(index, change, place) =>
    Printf.sprintf(
      "%s %d %s",
      switch (place) {
      | Any_type => "type"
      | Annotation => "annotation"
      | Type_argument => "type argument"
      },
      index,
      show_change(change),
    )
  | Spell_out(index) =>
    Printf.sprintf("name %d of a module's type written out", index)
  | Number(index, quoted) =>
    Printf.sprintf(
      "%s %d replaced by 10",
      quoted ? "quoted number" : "number",
      index,
    )
  | Label(index, label) =>
    Printf.sprintf("label %d replaced by %s", index, Label.show_term(label))
  | Rename(index, uses) =>
    Printf.sprintf(
      "variable %d renamed%s",
      index,
      uses ? "" : " where it is bound",
    )
  | Erase(index) => Printf.sprintf("name %d erased where it is bound", index)
  | Fill(index, wild) =>
    Printf.sprintf(
      "pattern hole %d filled with %s",
      index,
      wild ? "_" : "a name",
    )
  | Pattern_number(index, n) =>
    Printf.sprintf("number %d in a pattern becomes %d", index, n)
  | Add(index, shadows) =>
    Printf.sprintf(
      "a definition added after %d%s",
      index,
      shadows ? ", of a name in use" : "",
    )
  | Delete(index) => Printf.sprintf("definition %d deleted", index)
  | Swap(index) =>
    Printf.sprintf("definition %d swapped with the next", index)
  | Apply(index) => Printf.sprintf("application %d at another type", index);

let show_probing = ({ all, own }: probing): string =>
  (all ? "all probes and " : "probes ")
  ++ String.concat(
       ~sep=", ",
       List.map(own, ~f=((place, n)) =>
         switch (place) {
         | Anywhere => Int.to_string(n)
         | At_module => "at module " ++ Int.to_string(n)
         }
       ),
     );

let gen_edit = (st): edit => {
  let index = QCheck.Gen.int_range(0, 999, st);
  if (percent(50, st)) {
    switch (QCheck.Gen.int_range(0, 8, st)) {
    | 6 => Erase(index)
    | 7 => Fill(index, percent(30, st))
    | 8 => Pattern_number(index, QCheck.Gen.int_range(0, 9, st))
    | 0 => Rename(index, percent(70, st))
    | 1 => Add(index, percent(60, st))
    | 2 => Delete(index)
    | 3 => Swap(index)
    | 4 => Spell_out(index)
    | _ => Apply(index)
    };
  } else if (percent(35, st)) {
    Number(index, percent(50, st));
  } else if (percent(30, st)) {
    Label(index, pick(written_labels, st));
  } else {
    let change =
      pick(pick([written_changes, label_changes, sum_changes], st), st);
    Type(index, change, pick([Any_type, Annotation, Type_argument], st));
  };
};

/* Results compared as they are shown: `_=1` is not `1`, nor is a label hole a
   malformed label, nor `A + B` the type `B + A`, and a function has its name. */
let testable_as_shown =
  Alcotest.testable(
    Fmt.using(
      e => {
        /* The text of a function does not have its name. */
        let names = ref([]);
        let f_exp = (continue, e: Exp.t) => {
          switch (e.term) {
          | Fun(_, _, _, Some(name))
          | TypFun(_, _, Some(name)) => names := [name, ...names^]
          /* No other form has a name that its text does not show. */
          | _ => ()
          };
          continue(e);
        };
        ignore(Exp.map_term(~f_exp, e));
        QCheck_Util.show_core_exp(e)
        ++ " with functions named "
        ++ String.concat(~sep=", ", List.rev(names^));
      },
      Fmt.string,
    ),
    Equality.(
      equality({
        ...semantic_settings,
        ignore_explicit_unlabelling: false,
        ignore_function_names: false,
        sums_as_maps: false,
        ignore_unknown_provenance: false,
      })
    ).
      exp,
  );

let edit_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=1000,
    "Incremental eval agrees with fresh eval after each of a few edits",
    QCheck.make(
      ~print=
        ((src, edits, (before, after))) =>
          Printf.sprintf(
            "%s\nwith %s; %s, then %s",
            src,
            String.concat(~sep=", then ", List.map(edits, ~f=show_edit)),
            show_probing(before),
            show_probing(after),
          ),
      ~shrink=QCheck.Shrink.(triple(nil, list, nil)),
      QCheck.Gen.triple(
        gen_program,
        st => List.init(pick([1, 1, 2, 4], st), ~f=_ => gen_edit(st)),
        st => {
          let before = gen_probing(st);
          (before, percent(60, st) ? before : gen_probing(st));
        },
      ),
    ),
    ((src, edits, (before, after))) => {
      let exp = parse(src);
      let edited =
        List.folding_map(
          edits,
          ~init=exp,
          ~f=(exp, edit) => {
            let edited = apply_edit(edit, exp);
            (edited, edited);
          },
        );
      Test_Evaluator_Properties.check_incremental_runs(
        ~step_limit=100_000,
        ~same=Alcotest.equal(testable_as_shown),
        ~msg="Incremental eval and fresh eval agree",
        ~require_comparison=true,
        ~may_diverge=true,
        [
          (probes_of(exp, before), exp),
          ...List.map(edited, ~f=exp => (probes_of(exp, after), exp)),
        ],
      );
      true;
    },
  );

/* Where the program has another term at an id than what the user wrote there:
   the tuple that closes a module, and a fixpoint. */
let test_other_term_at_id = () =>
  List.iter(
    [
      ("module M = { let a = 2 } in M.a", `None),
      ("let y = 2 in module M = { let b = y; let a = 1 } in M.a", `Module),
      (
        "let f = 2 in let f : Int -> Int = fun n -> if n == 0 then 0 else f(n - 1) in f(1)",
        `Fun,
      ),
    ],
    ~f=((src, probed)) => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let own = ref([]);
      let f_exp = (continue, e: Exp.t) => {
        switch (e.term, probed) {
        | (Module(_), `Module)
        | (Fun(_), `Fun) => own := [Exp.rep_id(e), ...own^]
        /* Only the forms above are probed. */
        | _ => ()
        };
        continue(e);
      };
      ignore(Exp.map_term(~f_exp, exp));
      let probes: Test_Evaluator_Prelude.probes = {
        all: false,
        own: own^,
      };
      Test_Evaluator_Properties.check_incremental_against_fresh(
        ~same=Alcotest.equal(testable_as_shown),
        ~msg=src,
        ~require_comparison=true,
        ~probes_before=probes,
        ~probes_after=probes,
        exp,
        Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=5, exp),
      );
    },
  );

/* A name is erased where it is bound, and written again. */
let test_erase_and_fill = () =>
  List.iter(
    [
      "let x = 1 in let y = 2 * 3 in x + 10",
      "let x = 2 * 3 in x + 1",
      "(fun x -> x + 1)(2 * 3)",
      "case [1, 2] | x::rest => rest | [] => [] end",
      /* waits without the name */
      "case 5 | x => x + 1 | _ => 8 end",
    ],
    ~f=src => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      List.iter(
        List.range(0, List.length(bound_names(exp))),
        ~f=index => {
          let erased = apply_edit(Erase(index), exp);
          let filled = apply_edit(Fill(0, false), erased);
          let probes: Test_Evaluator_Prelude.probes = {
            all: true,
            own: [],
          };
          Test_Evaluator_Properties.check_incremental_runs(
            ~same=Alcotest.equal(testable_as_shown),
            ~msg=src,
            ~require_comparison=true,
            List.map([exp, erased, filled, erased], ~f=exp => (probes, exp)),
          );
        },
      );
    },
  );

/* A branch after one with a hole comes to match the value, by which the `case`
   waits, and then no longer does. */
let test_later_branch_edited = () =>
  List.iter(
    [
      "case 2 + 3 | ? => 1 + 1 | 6 => 2 end",
      "let f = fun x -> case x | ? => 1 + 1 | 6 => 2 end in f(5) + f(4)",
      "case (5, 2 * 3) | (?, y) => y + 1 | (6, _) => 2 end",
    ],
    ~f=src => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let becomes = n => apply_edit(Pattern_number(0, n), exp);
      let probes: Test_Evaluator_Prelude.probes = {
        all: true,
        own: [],
      };
      Test_Evaluator_Properties.check_incremental_runs(
        ~same=Alcotest.equal(testable_as_shown),
        ~msg=src,
        ~require_comparison=true,
        List.map([exp, becomes(5), exp], ~f=exp => (probes, exp)),
      );
    },
  );

/* A probe on a module captures the variables that the module reads from around
   it, not its members. */
let test_module_probe_captures = () => {
  let exp =
    Test_Evaluator_Prelude.parse_exp(
      "let y = 5 in module M = { let a = y; let b = a } in M.b",
    );
  let own = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Module(_) => own := [Exp.rep_id(e), ...own^]
    /* Only the module is probed. */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  let probes: Test_Evaluator_Prelude.probes = {
    all: false,
    own: own^,
  };
  let (info_map, elab) =
    Test_Evaluator_Prelude.statics_with_probes(probes, exp);
  let eval_info =
    Test_Evaluator_Prelude.eval_info_with_probes(probes, exp, info_map);
  let (_, state) =
    Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
  Alcotest.(check(list(string)))(
    "captured",
    ["y"],
    Id.Map.to_alist(EvaluatorState.get_probes(state))
    |> List.concat_map(~f=((_, samples)) => samples)
    |> List.concat_map(~f=(s: Sample.t) =>
         List.map(s.env, ~f=(e: Sample.Env.entry) => e.binding.name)
       ),
  );
};

let tests = (
  "Evaluator.IncrTypes",
  edit_law
  @ [
    Alcotest.test_case(
      "A name erased where it is bound, and written again",
      `Quick,
      test_erase_and_fill,
    ),
    Alcotest.test_case(
      "A later branch comes to match, and no longer does",
      `Quick,
      test_later_branch_edited,
    ),
    Alcotest.test_case(
      "Ids at which the program has another term",
      `Quick,
      test_other_term_at_id,
    ),
    Alcotest.test_case(
      "A probe on a module captures what the module reads",
      `Quick,
      test_module_probe_captures,
    ),
  ],
);
