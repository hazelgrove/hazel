open Language;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch after an edit of a
   type: a type argument, an annotation, an ascription or an alias. The
   programs are generated as text, well typed, small, and dense in the forms
   where a type reaches the result: type functions applied at several types,
   aliases, annotations that say less than is known (`?`), labels that an
   annotation gives to an expression without them, patterns of several names
   and recursive definitions. No binder shadows another, and a recursive call
   is on a smaller argument, so that every program terminates. The edit may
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
  /* a labeled tuple, of one field or more */
  | Labeled(list((string, ty)));

let rec show = (t: ty): string =>
  switch (t) {
  | Int => "Int"
  | String => "String"
  | Bool => "Bool"
  | Param => "a"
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
  | Bool => t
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
  | (Int | String | Bool | List(_) | Pair(_) | Arrow(_) | Labeled(_), _) =>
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
      List.map(fields, ~f=((label, t)) => (x ++ "." ++ label, t))
    | Int
    | String
    | Bool
    | Param
    | List(_)
    | Pair(_)
    | Arrow(_) => []
    };
  {
    ...scope,
    vars: [(x, t), ...fields] @ scope.vars,
    names: scope.names + 1,
  };
};
/* a name not in scope */
let fresh = (scope: scope): string => "x" ++ Int.to_string(scope.names);

/* The generators take the random state last, as QCheck.Gen's do. */
let pick = QCheck.Gen.oneof_list;
let percent = (p, st) => QCheck.Gen.int_range(1, 100, st) <= p;

let rec gen_ty = (depth, st): ty =>
  if (depth == 0) {
    pick([Int, Int, String, Bool], st);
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
          [["a"], ["a"], ["a", "b"], ["b", "a"], ["a", "b", "c"]],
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
  let x = fresh(scope);
  let intro = () =>
    switch (t) {
    | Int => Int.to_string(QCheck.Gen.int_range(0, 9, st))
    | String => pick(["\"s\"", "\"t\""], st)
    | Bool => pick(["true", "false"], st)
    | Param => "?"
    | List(t) => percent(70, st) ? "[" ++ exp(t) ++ "]" : "[]"
    | Pair(t1, t2) => Printf.sprintf("(%s, %s)", exp(t1), exp(t2))
    | Arrow(t1, t2) =>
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
  | Arrow(_) => gen_exp(scope, t, depth, st)
  };

/* `x` in a pattern, annotated with its type or not */
let gen_binder = (scope, (x, t), st): string =>
  percent(60, st) ? x ++ " : " ++ written(scope, t, st) : x;

/* Several names defined at once, in a tuple */
let gen_tuple_definition = (scope: scope, st): (scope, string) => {
  let t1 = gen_ty(1, st);
  let t2 = gen_ty(1, st);
  let x1 = fresh(scope);
  let scope1 = bind(scope, x1, t1);
  let x2 = fresh(scope1);
  let binder1 = gen_binder(scope, (x1, t1), st);
  let binder2 = gen_binder(scope, (x2, t2), st);
  let labeled = Labeled([("a", t1), ("b", t2)]);
  let (pattern, definition) =
    switch (pick([`Each, `Whole, `Labels], st)) {
    | `Each => (
        Printf.sprintf("(%s, %s)", binder1, binder2),
        gen_exp(scope, Pair(t1, t2), 3, st),
      )
    | `Whole => (
        Printf.sprintf(
          "(%s, %s) : %s",
          x1,
          x2,
          written(scope, Pair(t1, t2), st),
        ),
        gen_exp(scope, Pair(t1, t2), 3, st),
      )
    | `Labels => (
        Printf.sprintf(
          "(a=%s, b=%s) : %s",
          x1,
          x2,
          written(scope, labeled, st),
        ),
        gen_for(scope, labeled, 3, st),
      )
    };
  (
    bind(scope1, x2, t2),
    Printf.sprintf("let %s = %s in", pattern, definition),
  );
};

/* One recursive function, or two that may call each other. A call is on a
   smaller argument, or on the same one from the second to the first. Past 2
   the recursion ends at once, so that a program takes few steps. */
let gen_recursive_definition = (scope: scope, st): (scope, string) => {
  let f1 = fresh(scope);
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
    let binder1 = gen_binder(scope, (f1, Arrow(Int, t1)), st);
    let binder2 = gen_binder(scope, (f2, Arrow(Int, t2)), st);
    let smaller = [call(f1, smaller, t1), call(f2, smaller, t2)];
    let definition1 = gen_function(smaller, t1);
    let definition2 = gen_function([call(f1, n, t1), ...smaller], t2);
    (
      bind_function(bind_function(scope, f1, t1), f2, t2),
      Printf.sprintf(
        "let (%s, %s) = (%s, %s) in",
        binder1,
        binder2,
        definition1,
        definition2,
      ),
    );
  };
};

/* A definition, and the scope after it */
let gen_definition = (scope: scope, st): (scope, string) =>
  if (percent(25, st)) {
    gen_recursive_definition(scope, st);
  } else if (percent(20, st)) {
    gen_tuple_definition(scope, st);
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
    let x = fresh(scope);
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
    List.init(QCheck.Gen.int_range(1, 4, st), ~f=Fn.id)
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

let parse = (src: string): Exp.t =>
  switch (FastParse.of_text(~root=Exp, src)) {
  | Some(segment) => MakeTerm.go(segment).term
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
  let labeled = (label, t: Typ.t): Typ.t =>
    Typ.fresh(TupLabel(Typ.fresh(Label(label)), t));
  let fields =
    switch (t.term) {
    | Prod(ts) => ts
    /* Only a tuple has fields, whatever other types there are. */
    | _ => []
    };
  let labels = List.filter_map(fields, ~f=Typ.match_tup_label);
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
    switch (fields, labels) {
    | ([], _) => Some(Typ.fresh(Prod([labeled("a", t)])))
    | ([_, ..._], []) =>
      let names = ["a", "b", "c", "d"];
      List.length(fields) <= List.length(names)
        ? Some({
            ...t,
            term:
              Prod(
                List.map2_exn(
                  List.take(names, List.length(fields)),
                  fields,
                  ~f=labeled,
                ),
              ),
          })
        : None;
    | ([_, ..._], [_, ..._]) => None
    }
  | Drop_labels =>
    switch (labels) {
    | [] => None
    | [(_, only)] when List.length(fields) == 1 => Some(only)
    | [_, ..._] =>
      let unlabeled = (t: Typ.t) =>
        Option.value_map(Typ.match_tup_label(t), ~default=t, ~f=snd);
      Some({
        ...t,
        term: Prod(List.map(fields, ~f=unlabeled)),
      });
    }
  | Rename_labels =>
    let renamed = (t: Typ.t): Typ.t =>
      switch (Typ.match_tup_label(t)) {
      | Some((label, t)) =>
        labeled(String.equal(label, "a") ? "b" : "a" ++ label, t)
      | None => t
      };
    List.is_empty(labels)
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
      switch (t.term) {
      /* The name of a field is not a type. */
      | Label(_) => t
      /* Every type is one to edit, whatever its form. */
      | _ =>
        switch (apply_change(change, t)) {
        | None => continue(t)
        | Some(changed) =>
          let here = Option.equal(Int.equal, at, Some(count^));
          count := count^ + 1;
          here ? changed : continue(t);
        }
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

let qcheck_incremental_matches_fresh_after_type_edit =
  QCheck.Test.make(
    ~name="Incremental eval agrees with fresh eval after an edit of a type",
    ~count=1000,
    QCheck.make(
      ~print=
        ((src, index, change, place)) =>
          Printf.sprintf(
            "%s\nwith %s %d %s",
            src,
            switch (place) {
            | Any_type => "type"
            | Annotation => "annotation"
            },
            index,
            show_change(change),
          ),
      QCheck.Gen.quad(
        gen_program,
        QCheck.Gen.int_range(0, 999),
        st => pick(percent(50, st) ? written_changes : label_changes, st),
        pick([Any_type, Annotation]),
      ),
    ),
    ((src, index, change, place)) => {
      let exp = parse(src);
      Test_Evaluator_Properties.check_incremental_against_fresh(
        ~step_limit=100_000,
        ~testable=Test_Evaluator_Properties.testable_core_exp,
        ~msg="Incremental eval and fresh eval agree",
        ~require_comparison=true,
        exp,
        edit_type(~index, ~change, ~place, exp),
      );
      true;
    },
  );

let tests = (
  "Evaluator.IncrTypes",
  [
    QCheck_alcotest.to_alcotest(
      qcheck_incremental_matches_fresh_after_type_edit,
    ),
  ],
);
