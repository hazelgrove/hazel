open Language;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch after an edit of a
   type (a type argument, an annotation, an ascription or an alias), of a label
   or of a number, and with any probes in the two runs. The
   programs are generated as text, well typed, small, and dense in the forms
   where a type reaches the result: type functions applied at several types,
   aliases, annotations that say less than is known (`?`), labels that an
   annotation gives to an expression without them, patterns of several names,
   recursive definitions, derivation terms that quote others, modules of which
   only a type is used, and values that are thrown away. No binder shadows
   another, and a recursive call is on a smaller argument, so that every
   program terminates. A label can be written `_` or be a hole. The edit may
   well make the program ill typed. The law holds all the same. */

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
  | Quoted;

let rec show = (t: ty): string =>
  switch (t) {
  | Int => "Int"
  | String => "String"
  | Bool => "Bool"
  | Param => "a"
  | Quoted => "ALFAExp"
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
  | Quoted => t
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
      Int | String | Bool | List(_) | Pair(_) | Arrow(_) | Labeled(_) | Quoted,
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
    | Quoted => []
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
  | Labeled(_) => "x" ++ Int.to_string(scope.names)
  };

/* The generators take the random state last, as QCheck.Gen's do. */
let pick = QCheck.Gen.oneof_list;
let percent = (p, st) => QCheck.Gen.int_range(1, 100, st) <= p;

let rec gen_ty = (depth, st): ty =>
  if (depth == 0) {
    pick([Int, Int, String, Bool, Quoted], st);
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

let rec gen_exp = (scope: scope, t: ty, depth: int, st): string => {
  let exp = (~scope=scope, t) => gen_exp(scope, t, depth - 1, st);
  let written = t => written(scope, t, st);
  let intro = () =>
    switch (t) {
    | Int => Int.to_string(QCheck.Gen.int_range(0, 9, st))
    | String => pick(["\"s\"", "\"t\""], st)
    | Bool => pick(["true", "false"], st)
    | Param => "?"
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
      let body = exp(~scope=bind(scope, x, t1), t2);
      Printf.sprintf("(fun %s%s -> %s)", x, annotation, body);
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
      let body = exp(~scope=bind(scope, x, t1), t);
      Printf.sprintf("(case %s | %s => %s end)", exp(t1), x, body);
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
  | Quoted => gen_exp(scope, t, depth, st)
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
      | Quoted => ("", "")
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

/* `let _ = e`, mostly with `e` a variable in scope: something that is read, but
   that no result shows */
let gen_thrown_away = (scope: scope, st): string => {
  let t =
    List.is_empty(scope.vars) ? gen_ty(1, st) : snd(pick(scope.vars, st));
  "let _ = " ++ gen_exp(scope, t, 0, st);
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

/* A definition, and the scope after it */
let gen_definition = (scope: scope, st): (scope, string) =>
  if (percent(20, st)) {
    gen_module_definition(scope, st);
  } else if (percent(10, st)) {
    (scope, gen_thrown_away(scope, st) ++ " in");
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
      percent(70, st)
        ? Printf.sprintf(
            "let %s : poly a -> %s = typfun a -> %s in",
            f,
            show(t),
            body,
          )
        : Printf.sprintf(
            "let %s = typfun a -> (%s : %s) in",
            f,
            body,
            show(t),
          ),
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
  List.map(aliases, ~f=((name, t)) =>
    Printf.sprintf("type %s = %s in", name, show(t))
  )
  @ definitions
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

/* An edit of a type: what is written in its place, or a change of the labels
   of its fields */
type change =
  | Write(string)
  | Add_labels
  | Drop_labels
  | Rename_labels
  | Reverse_fields;

let show_change =
  fun
  | Write(t) => "replaced by " ++ t
  | Add_labels => "given labels"
  | Drop_labels => "without its labels"
  | Rename_labels => "with other labels"
  | Reverse_fields => "with its fields reversed";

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
  };
};

/* Which types an edit may be of: any, or the annotations of what the program
   defines. What reads a definition depends on its annotation, though the
   definition itself does not show it. */
type place =
  | Any_type
  | Annotation;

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
    };
  };
  let unchanged = visit(None);
  if (count^ > 0) {
    visit(Some(index mod count^));
  } else {
    switch (change, place) {
    | (Write(_), Any_type) => unchanged
    | (
        Write(_) | Add_labels | Drop_labels | Rename_labels | Reverse_fields,
        Any_type | Annotation,
      ) =>
      edit_type(~index, ~change=Write("?"), ~place=Any_type, exp)
    };
  };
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
  /* and whether it is one in a derivation term */
  | Number(int, bool)
  | Label(int, Label.term);

let apply_edit = (edit: edit, exp: Exp.t): Exp.t =>
  switch (edit) {
  | Type(index, change, place) => edit_type(~index, ~change, ~place, exp)
  | Number(index, quoted) => edit_number(~index, ~quoted, exp)
  | Label(index, label) => edit_label(~index, ~label, exp)
  };

let show_edit =
  fun
  | Type(index, change, place) =>
    Printf.sprintf(
      "%s %d %s",
      switch (place) {
      | Any_type => "type"
      | Annotation => "annotation"
      },
      index,
      show_change(change),
    )
  | Number(index, quoted) =>
    Printf.sprintf(
      "%s %d replaced by 10",
      quoted ? "quoted number" : "number",
      index,
    )
  | Label(index, label) =>
    Printf.sprintf("label %d replaced by %s", index, Label.show_term(label));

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
  if (percent(35, st)) {
    Number(index, percent(50, st));
  } else if (percent(30, st)) {
    Label(index, pick(written_labels, st));
  } else {
    let change = pick(percent(50, st) ? written_changes : label_changes, st);
    Type(index, change, pick([Any_type, Annotation], st));
  };
};

/* Results compared as they are shown: `_=1` is not `1`, nor is a label hole a
   malformed label. */
let testable_as_shown =
  Alcotest.testable(
    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
    Equality.(
      equality({
        ...semantic_settings,
        ignore_explicit_unlabelling: false,
        ignore_unknown_provenance: false,
      })
    ).
      exp,
  );

let qcheck_incremental_matches_fresh_after_edit =
  QCheck.Test.make(
    ~name=
      "Incremental eval agrees with fresh eval after an edit of a type, label or number",
    ~count=400,
    QCheck.make(
      ~print=
        ((src, edit, (before, after))) =>
          Printf.sprintf(
            "%s\nwith %s; %s, then %s",
            src,
            show_edit(edit),
            show_probing(before),
            show_probing(after),
          ),
      QCheck.Gen.triple(
        gen_program,
        gen_edit,
        st => {
          let before = gen_probing(st);
          (before, percent(60, st) ? before : gen_probing(st));
        },
      ),
    ),
    ((src, edit, (before, after))) => {
      let exp = parse(src);
      Test_Evaluator_Properties.check_incremental_against_fresh(
        ~step_limit=100_000,
        ~testable=testable_as_shown,
        ~msg="Incremental eval and fresh eval agree",
        ~require_comparison=true,
        ~probes_before=probes_of(exp, before),
        ~probes_after=probes_of(exp, after),
        exp,
        apply_edit(edit, exp),
      );
      true;
    },
  );

/* The entries of the eval info that lack a name which what is recorded for them
   depends on, with those names: names free in the program term, variables
   quoted in it, and what the probes inside capture. So that Exp.free_vars
   gives all of them, each quotation and probed expression is replaced by a
   tuple that has its names as variables. */
let missing_names =
    (probes: Test_Evaluator_Prelude.probes, exp: Exp.t)
    : list((Exp.t, list(Var.t))) => {
  let (info_map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  let eval_info =
    Test_Evaluator_Prelude.eval_info_with_probes(probes, exp, info_map, elab);
  let tuple = (es: list(Exp.t)): Exp.t =>
    Exp.fresh(Tuple(List.map(es, ~f=e => Grammar.Unlabeled(e))));
  let var = (x: Var.t): Exp.t => Exp.fresh(Var(x));
  let quoted = (drv: Drv.Any.t): list(Exp.t) => {
    let found = ref([]);
    let f_exp = (continue, e: Drv.Exp.t) => {
      switch (e.term) {
      | Quote(x) => found := [var(x), ...found^]
      /* gen_program quotes variables only as expressions. */
      | _ => ()
      };
      continue(e);
    };
    ignore(DrvTermBase.Any.map_term(~f_exp, drv));
    found^;
  };
  let with_names_written = (e: Exp.t): Exp.t =>
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          let captured =
            switch (Id.Map.find(eval_info.targets, Exp.rep_id(e))) {
            | Some({ refs }: Sample.capture_spec) =>
              List.map(refs, ~f=(b: Binding.t) => var(b.name))
            | None => []
            };
          let e =
            switch (e.term) {
            | DrvQuote(drv, _) => tuple(quoted(drv))
            /* Exp.free_vars finds the names in any other form. */
            | _ => continue(e)
            };
          List.is_empty(captured) ? e : tuple([e, ...captured]);
        },
      e,
    );
  Id.Map.data(eval_info.statics)
  |> List.filter_map(~f=({ program_term, names, _ }: EvalInfo.entry) =>
       switch (
         Exp.free_vars(with_names_written(program_term))
         |> List.filter(~f=x => !List.mem(names, x, ~equal=String.equal))
       ) {
       | [] => None
       | [_, ..._] as missing => Some((program_term, missing))
       }
     );
};
/* An entry with a name too many is only reused less, but one with a name
   missing gives a stale result: EvalInfo takes the names from the co_ctx of the
   Info at an id, and the elaborated program may have another term there. */
let qcheck_entries_have_their_names =
  QCheck.Test.make(
    ~name="Entries have every name that they depend on",
    ~count=200,
    QCheck.make(
      ~print=
        ((src, edit, probing)) =>
          Printf.sprintf(
            "%s\nwith %s; %s",
            src,
            show_edit(edit),
            show_probing(probing),
          ),
      QCheck.Gen.triple(gen_program, gen_edit, gen_probing),
    ),
    ((src, edit, probing)) => {
      let exp = apply_edit(edit, parse(src));
      switch (missing_names(probes_of(exp, probing), exp)) {
      | [] => true
      | [(e, names), ..._] =>
        QCheck.Test.fail_reportf(
          "%s at %s",
          String.concat(~sep=", ", names),
          QCheck_Util.show_core_exp(e),
        )
      };
    },
  );
let qcheck_entries_of_any_program_have_their_names =
  QCheck.Test.make(
    ~name="Entries of any program have every name that they depend on",
    ~count=300,
    QCheck.pair(
      QCheck_Util.arb_exp(~minimal_idents=true, 40),
      QCheck.make(~print=show_probing, gen_probing),
    ),
    ((exp, probing)) =>
    switch (Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp)) {
    /* Some random programs make statics fail. */
    | exception (Failure(_)) => true
    | _ => List.is_empty(missing_names(probes_of(exp, probing), exp))
    }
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
        ~testable=testable_as_shown,
        ~msg=src,
        ~require_comparison=true,
        ~probes_before=probes,
        ~probes_after=probes,
        exp,
        Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=5, exp),
      );
    },
  );

let tests = (
  "Evaluator.IncrTypes",
  [
    QCheck_alcotest.to_alcotest(qcheck_incremental_matches_fresh_after_edit),
    QCheck_alcotest.to_alcotest(qcheck_entries_have_their_names),
    QCheck_alcotest.to_alcotest(
      qcheck_entries_of_any_program_have_their_names,
    ),
    Alcotest.test_case(
      "Ids at which the program has another term",
      `Quick,
      test_other_term_at_id,
    ),
  ],
);
