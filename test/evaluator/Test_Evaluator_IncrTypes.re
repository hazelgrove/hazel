open Language;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch after an edit of a
   type: a type argument, an annotation, an ascription or an alias. The
   programs are generated as text, well typed, small, and dense in the forms
   where a type reaches the result: type functions applied at several types,
   aliases, annotations that say less than is known (`?`), and all of these
   under binders that shadow nothing, so that every program terminates. The
   edit may well make the program ill typed. The law holds all the same. */

type ty =
  | Int
  | String
  | Bool
  /* the parameter of the enclosing type function */
  | Param
  | List(ty)
  | Pair(ty, ty)
  | Arrow(ty, ty);

let rec show = (t: ty): string =>
  switch (t) {
  | Int => "Int"
  | String => "String"
  | Bool => "Bool"
  | Param => "a"
  | List(t) => "[" ++ show(t) ++ "]"
  | Pair(t1, t2) => "(" ++ show(t1) ++ ", " ++ show(t2) ++ ")"
  | Arrow(t1, t2) => "(" ++ show(t1) ++ " -> " ++ show(t2) ++ ")"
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
  | (Int | String | Bool | List(_) | Pair(_) | Arrow(_), _) => None
  };

type scope = {
  aliases: list((string, ty)),
  vars: list((string, ty)),
  type_functions: list((string, signature)),
};

let bind = (scope: scope, x: string, t: ty): scope => {
  ...scope,
  vars: [(x, t), ...scope.vars],
};
/* a name not in scope */
let fresh = (scope: scope): string =>
  "x" ++ Int.to_string(List.length(scope.vars));

/* The generators take the random state last, as QCheck.Gen's do. */
let pick = QCheck.Gen.oneof_list;
let percent = (p, st) => QCheck.Gen.int_range(1, 100, st) <= p;

let rec gen_ty = (depth, st): ty =>
  if (depth == 0) {
    pick([Int, Int, String, Bool], st);
  } else {
    let ty = () => gen_ty(depth - 1, st);
    switch (pick([`Base, `Base, `Base, `List, `Pair, `Arrow], st)) {
    | `Base => gen_ty(0, st)
    | `List => List(ty())
    | `Pair => Pair(ty(), ty())
    | `Arrow => Arrow(ty(), ty())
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
    | `Asc => Printf.sprintf("(%s : %s)", exp(t), written(t))
    | `If =>
      Printf.sprintf("(if %s then %s else %s)", exp(Bool), exp(t), exp(t))
    | `Let =>
      let t1 = gen_ty(1, st);
      let body = exp(~scope=bind(scope, x, t1), t);
      Printf.sprintf(
        "(let %s : %s = %s in %s)",
        x,
        written(t1),
        exp(t1),
        body,
      );
    | `Ap =>
      let t1 = gen_ty(1, st);
      Printf.sprintf("%s(%s)", exp(Arrow(t1, t)), exp(t1));
    | `Case =>
      let t1 = gen_ty(1, st);
      let body = exp(~scope=bind(scope, x, t1), t);
      Printf.sprintf("(case %s | %s => %s end)", exp(t1), x, body);
    };
  };
};

/* A definition, and the scope after it */
let gen_definition = (scope: scope, st): (scope, string) =>
  if (List.is_empty(scope.type_functions) || percent(40, st)) {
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
    let body = gen_exp(scope, t, 3, st);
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
           type_functions: [],
         },
         ~f=(scope, _) =>
         gen_definition(scope, st)
       );
  List.map(aliases, ~f=((name, t)) =>
    Printf.sprintf("type %s = %s in", name, show(t))
  )
  @ definitions
  @ [gen_exp(scope, gen_ty(1, st), 3, st)]
  |> String.concat(~sep="\n");
};

let parse = (src: string): Exp.t =>
  switch (FastParse.of_text(~root=Exp, src)) {
  | Some(segment) => MakeTerm.go(segment).term
  | None => failwith("could not parse: " ++ src)
  };

/* What an edit writes in the place of a type */
let replacements = [
  "Int",
  "String",
  "Bool",
  "?",
  "a",
  "[Int]",
  "Int -> Int",
  "(String, Int)",
];

/* `exp` with its type number `index`, modulo how many there are, replaced by
   the type written `to_`, everything else keeping its id. */
let replace_type = (~index: int, ~to_: string, exp: Exp.t): Exp.t => {
  let to_ =
    switch (parse("? : " ++ to_).term) {
    | Asc(_, t) => t
    /* An ascription was written, so any other form means that the
       replacement does not parse. */
    | _ => failwith("not a type: " ++ to_)
    };
  let count = ref(0);
  let visit = (at: option(int)) => {
    count := 0;
    TermBase.Exp.map_term(
      ~f_typ=
        (continue, t: Typ.t) => {
          let here = Option.equal(Int.equal, at, Some(count^));
          count := count^ + 1;
          here
            ? {
              ...t,
              term: to_.term,
            }
            : continue(t);
        },
      exp,
    );
  };
  let unchanged = visit(None);
  count^ == 0 ? unchanged : visit(Some(index mod count^));
};

let qcheck_incremental_matches_fresh_after_type_edit =
  QCheck.Test.make(
    ~name="Incremental eval agrees with fresh eval after an edit of a type",
    ~count=1000,
    QCheck.make(
      ~print=
        ((src, index, to_)) =>
          Printf.sprintf("%s\nwith type %d replaced by %s", src, index, to_),
      QCheck.Gen.triple(
        gen_program,
        QCheck.Gen.int_range(0, 999),
        pick(replacements),
      ),
    ),
    ((src, index, to_)) => {
      let exp = parse(src);
      Test_Evaluator_Properties.check_incremental_against_fresh(
        ~testable=Test_Evaluator_Properties.testable_core_exp,
        ~msg="Incremental eval and fresh eval agree",
        ~require_comparison=true,
        exp,
        replace_type(~index, ~to_, exp),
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
