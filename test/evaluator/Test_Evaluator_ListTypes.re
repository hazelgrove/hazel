/* A list value keeps the type of its program. The programs build lists by
   literal, cons, append, tail, projection and builtin, with parts of their
   types hidden behind `?`, so the element types that meet at a step often say
   more or less than each other. Each has no static error. Every
   element in its value agrees with the type its list carries (one whose cast
   failed is of the type of the cast), and the value's type says no less than
   the program's. */

open Language;

type ty =
  | Int
  | String
  | Hole
  | List(ty)
  | Pair(ty, ty);

let rec print_ty = (ty: ty): string =>
  switch (ty) {
  | Int => "Int"
  | String => "String"
  | Hole => "?"
  | List(ty) => "[" ++ print_ty(ty) ++ "]"
  | Pair(a, b) => "(" ++ print_ty(a) ++ ", " ++ print_ty(b) ++ ")"
  };

let below = (n, rs) => Stdlib.Random.State.int(rs, n);

let rec random_ty = (~depth=2, rs): ty =>
  switch (below(depth == 0 ? 3 : 6, rs)) {
  | 0 => Int
  | 1 => String
  | 2 => Hole
  | 3 =>
    let part = () => random_ty(~depth=depth - 1, rs);
    Pair(part(), part());
  | _ => List(random_ty(~depth=depth - 1, rs))
  };

/* `ty` with some of it behind `?`. */
let rec less = (ty: ty, rs): ty =>
  below(4, rs) == 0
    ? Hole
    : (
      switch (ty) {
      | List(ty) => List(less(ty, rs))
      | Pair(a, b) => Pair(less(a, rs), less(b, rs))
      | Int
      | String
      | Hole => ty
      }
    );

/* A pattern that binds nothing and gives what it matches the type `ty`, and a
   value it matches. */
let rec literal = (ty: ty): (string, string) =>
  switch (ty) {
  | Int => ("1", "1")
  | String => ("\"a\"", "\"a\"")
  | Hole => ("_", "1")
  | List(ty) =>
    let (p, e) = literal(ty);
    ("[" ++ p ++ "]", "[" ++ e ++ "]");
  | Pair(a, b) =>
    let (pa, ea) = literal(a);
    let (pb, eb) = literal(b);
    ("(" ++ pa ++ ", " ++ pb ++ ")", "(" ++ ea ++ ", " ++ eb ++ ")");
  };

/* An expression whose type agrees with `ty`, but for `?`. */
let rec exp = (~size: int, ty: ty, rs): string => {
  let sub = ty => exp(~size=size - 1, ty, rs);
  let f = Printf.sprintf;
  /* Often of another type, which `?` lets through. */
  let hidden = ty =>
    f(
      "(%s : ?)",
      below(2, rs) == 0 ? sub(ty) : sub(random_ty(~depth=1, rs)),
    );
  let any = () =>
    switch (below(6, rs)) {
    | 0 =>
      let (p, e) = literal(ty);
      f(
        "(case ([[%s, %s]] : [?]) | [%s, x] :: _ => x | _ => %s end)",
        e,
        hidden(ty),
        p,
        sub(ty),
      );
    | 1 =>
      f(
        "(type S = + Box(%s) in let x : ? = Box(%s) in type S = + Box(%s) in case x | Box(y) => y | _ => %s end)",
        print_ty(less(ty, rs)),
        hidden(ty),
        print_ty(ty),
        sub(ty),
      )
    | 2 => f("(%s : %s)", sub(ty), print_ty(less(ty, rs)))
    | 3 => f("(let x : ? = %s in x)", sub(ty))
    | 4 => f("(fun (x : %s) -> x)(%s)", print_ty(less(ty, rs)), sub(ty))
    | _ => f("(if true then %s else %s)", sub(ty), sub(less(ty, rs)))
    };
  switch (ty) {
  | Int => size == 0 ? "1" : any()
  | String => size == 0 ? "\"a\"" : any()
  | Hole => exp(~size, random_ty(~depth=1, rs), rs)
  | Pair(a, b) =>
    let sub = ty => exp(~size=max(0, size - 1), ty, rs);
    size == 0 || below(2, rs) == 0 ? f("(%s, %s)", sub(a), sub(b)) : any();
  | List(elem) when size == 0 =>
    below(2, rs) == 0
      ? f("([] : %s)", print_ty(ty)) : f("[%s]", exp(~size=0, elem, rs))
  | List(elem) =>
    let list = () => sub(List(less(elem, rs)));
    switch (below(14, rs)) {
    | 0 => f("[%s, %s]", sub(elem), sub(less(elem, rs)))
    | 1 => f("(%s :: %s)", sub(less(elem, rs)), list())
    | 2 => f("(%s @ %s)", list(), list())
    | 3 => f("(case %s | _ :: xs => xs | [] => [] end)", list())
    | 4 => f("[(a=%s), (a=%s)].a", sub(elem), sub(less(elem, rs)))
    | 5 => f("reverse(%s)", list())
    | 6 => f("cons(%s, %s)", hidden(elem), list())
    | 7 => f("rev_append(%s, %s)", list(), hidden(ty))
    | 8 => f("append(%s, %s)", hidden(ty), list())
    | 9 => f("(head([cons]))(%s, %s)", sub(elem), list())
    | 10 =>
      let (p, e) = literal(elem);
      f(
        "(case ([[%s], %s] : [?]) | [[%s], xs] :: _ => xs | _ => [] end)",
        e,
        hidden(ty),
        p,
      );
    | 11 =>
      let elem' = print_ty(less(elem, rs));
      f(
        "(type F = + F((%s, [%s]) -> [%s]) in case F(fun (x%s, xs%s) -> x :: xs) | F(g) => g(%s, %s) end)",
        elem',
        elem',
        elem',
        below(2, rs) == 0 ? "" : " : ?",
        below(2, rs) == 0 ? "" : " : ?",
        sub(elem),
        list(),
      );
    | _ => any()
    };
  };
};

/* The law of what a list carries: a cast to it leaves each element as it is.
   Evaluation takes this on trust, and skips the cast. What a list inside an
   element carries may say more, as a value may, and the cast gives it another
   type. A function is not seen into: a cast wraps it. Any `?` is the same. */
let passes = (e: Exp.t, ty: Typ.t): bool => {
  let plain = e => {
    let f_exp = (continue, e: Exp.t) =>
      switch (e.term) {
      | Fun(_)
      | TypFun(_)
      | BuiltinFun(_)
      | FixF(_)
      | Closure(_) => Exp.fresh(Undefined)
      /* Any other form is data, or holds it. */
      | _ => continue(e)
      };
    let f_typ = (continue, ty: Typ.t) =>
      switch (ty.term) {
      | Unknown(_) => Typ.temp(Unknown(Internal))
      /* Any other type is what its parts are. */
      | _ => continue(ty)
      };
    TermBase.Exp.map_term(~f_exp, ~f_typ, e);
  };
  Exp.fast_equal_ignoring_list_types(
    plain(Ascriptions.cast(e, ty)),
    plain(e),
  );
};

/* The lists in `e`, a program on its way or its value, that break the law with
   an element that is a value. */
let bad_lists = (e: Exp.t): list(Exp.t) => {
  let found = ref([]);
  let is_final = (e: Exp.t) =>
    switch (ValueChecker.check_value(Builtins.env_init, e)) {
    | Value
    | Indet => true
    | Expr => false
    };
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    /* What is under a binder has not run. */
    | Fun(_)
    | TypFun(_)
    | FixF(_)
    | Closure(_)
    | Let(_)
    | Match(_) => e
    | ListLit((es, ty)) =>
      if (List.exists(es, ~f=e => is_final(e) && !passes(e, ty))) {
        found := [e, ...found^];
      };
      continue(e);
    /* Any other form carries no element type. */
    | _ => continue(e)
    };
  ignore(TermBase.Exp.map_term(~f_exp, e): Exp.t);
  found^;
};

/* Whether a list in `value` is one that statics has still to give a type. */
let rec is_unsettled = (value: Exp.t): bool =>
  switch (value.term) {
  | ListLit((es, ty)) =>
    Typ.is_syn_switch(ty) || List.exists(es, ~f=is_unsettled)
  | Tuple(entries) =>
    List.exists(entries, ~f=entry => is_unsettled(TupleEntry.value(entry)))
  | Asc(e, _)
  | Ap(_, { term: Constructor(_), _ }, e) => is_unsettled(e)
  /* Any other form holds no list, or holds code that has not run. */
  | _ => false
  };

/* Read at once: typing a long program in takes most of a random case. */
let parse = (src: string): Exp.t =>
  Haz3lcore.(
    switch (
      FastParse.of_text(~root=Exp, src)
      |> Option.bind(~f=MakeTerm.for_projection)
    ) {
    | Some(Exp(e)) => e
    /* Whatever else it gives is no expression, so the editor's parser reads
       the text. */
    | _ => Test_Evaluator_Prelude.parse_exp(src)
    }
  );

let keeps_type = (src: string): bool => {
  let uexp = parse(src);
  let (info_map, elab) = StandaloneProgram.statics_and_elab(uexp);
  switch (Haz3lcore.ErrorPrint.all(info_map)) {
  | [_, ..._] => QCheck.assume_fail()
  | [] =>
    switch (Test_Statics_ElabTypes.differing(info_map, elab)) {
    | [] => ()
    | [first, ..._] =>
      QCheck.Test.fail_reportf("a cast is missing: %s\n%s", src, first)
    };
    let ty = Test_Evaluator_Prelude.elaborated_type(info_map, uexp);
    let value = Test_Evaluator_Prelude.evaluate(elab);
    let (value_map, _) = StandaloneProgram.statics_and_elab(value);
    let fail = what =>
      QCheck.Test.fail_reportf(
        "%s: %s\nis: %s",
        what,
        src,
        QCheck_Util.show_core_exp(value),
      );
    switch (bad_lists(value)) {
    | [_, ..._] => fail("an element is not of the type its list carries")
    | [] when is_unsettled(value) => fail("a list has no type yet")
    | [] =>
      switch (value.term, Statics.Map.ty_of(Exp.rep_id(value), value_map)) {
      /* Stuck on an operand whose cast failed. That operand has the meet of
         its casts for a type, so it can disagree with the other one. */
      | (Cons(_) | ListConcat(_), _) => true
      | (_, Some(value_ty))
          when Typ.is_more_precise(Ctx.empty, value_ty, ty) =>
        true
      | (_, Some(_) | None) => fail("the value's type says less")
      }
    };
  };
};

/* The types of the casts in a row on `e`, outermost first. */
let rec casts = (e: Exp.t): list(Typ.t) =>
  switch (e.term) {
  | Asc(e, ty) => [ty, ...casts(e)]
  /* Nothing else is a cast. */
  | _ => []
  };

/* The rows of two casts or more in `value`, each with what it is on: a
   part's own row begins below it, so the tail of a row is not one. */
let rows = (value: Exp.t): list((Exp.t, list(Typ.t))) => {
  let found = ref([]);
  let rec skip = (e: Exp.t) =>
    switch (e.term) {
    | Asc(e, _) => skip(e)
    /* Nothing else is a cast. */
    | _ => e
    };
  let rec go = (e: Exp.t): Exp.t =>
    TermBase.Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (casts(e)) {
          | [_, _, ..._] as row =>
            found := [(skip(e), row), ...found^];
            go(skip(e));
          | [_]
          | [] => continue(e)
          },
      e,
    );
  ignore(go(value): Exp.t);
  found^;
};

/* A value sent through any casts, each of its type or behind `?`. */
let cast_often = (rs): string => {
  let operand =
    switch (below(8, rs)) {
    | 0 => "?"
    | 1 => "(?)(1)"
    | 2 => "1"
    | 3 => "[]"
    | 4 => "(1, [?])"
    | 5 => "(1 :: ?)"
    | 6 => "(? @ [1])"
    | _ => exp(~size=1, random_ty(rs), rs)
    };
  /* Few types, so that they come back. */
  let tys = List.init(1 + below(3, rs), ~f=_ => random_ty(rs));
  let often = List.init(1 + below(8, rs), ~f=_ => below(3, rs));
  List.fold(
    often,
    ~init=operand,
    ~f=(e, i) => {
      let ty = print_ty(List.nth_exn(tys, i % List.length(tys)));
      below(2, rs) == 0
        ? Printf.sprintf("((%s : %s) : ?)", e, ty)
        : Printf.sprintf("(fun (x : %s) -> (x : ?))(%s : ?)", ty, e);
    },
  );
};

/* Every list on the way to the value of `src` keeps the law too. */
let keeps_law = (src: string): bool => {
  let (info_map, elab) = StandaloneProgram.statics_and_elab(parse(src));
  let rec go = (~fuel, e) =>
    switch (bad_lists(e)) {
    | [bad, ..._] =>
      QCheck.Test.fail_reportf(
        "an element does not pass the type its list carries: %s\nin: %s\nof: %s",
        QCheck_Util.show_core_exp(bad),
        QCheck_Util.show_core_exp(e),
        src,
      )
    | [] when fuel == 0 => true
    | [] =>
      switch (
        EvaluatorStep.get_status(
          ~settings=CoreSettings.on,
          e,
          Builtins.env_init,
        )
      ) {
      | AutoStep(step)
      | AvailableSteps([step, ..._]) =>
        switch (EvaluatorStep.take_step(step)) {
        | Some(e) => go(~fuel=fuel - 1, e)
        | None => true
        }
      | AvailableSteps([]) => true
      }
    };
  switch (Haz3lcore.ErrorPrint.all(info_map)) {
  | [_, ..._] => QCheck.assume_fail()
  | [] =>
    go(~fuel=60, elab) && go(~fuel=0, Test_Evaluator_Prelude.evaluate(elab))
  };
};

/* `v :: vs` and `vs @ us` of values that were made at any types. The step gives
   the type it is told, not one that a list came with. */
let steps_lawfully = ((v, (vs, us), ty)): bool => {
  open IdTagged.FreshGrammar;
  let value = src =>
    Test_Evaluator_Prelude.evaluate(
      snd(StandaloneProgram.statics_and_elab(parse(src))),
    );
  let ty = Test_Statics_Prelude.parse_typ(print_ty(ty));
  let keeps = (what, e) => {
    let list = Test_Evaluator_Prelude.evaluate(e);
    switch (list.term) {
    | ListLit((_, ty'))
        when
          Language.Typ.fast_equal(ty, ty') && List.is_empty(bad_lists(list)) =>
      true
    /* Another type, or not a list, of two lists. */
    | _ =>
      QCheck.Test.fail_reportf(
        "%s gives %s",
        what,
        QCheck_Util.show_core_exp(list),
      )
    };
  };
  let (vs, us) = (value(vs), value(us));
  keeps("::", Exp.cons(~ty, Ascriptions.cast(value(v), ty), vs))
  && keeps("@", Exp.list_concat(~ty, vs, us));
};
let random_steps = (~speed_level, ~count, name) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name,
      ~count,
      QCheck.make(
        rs => {
          let any = () => exp(~size=1, random_ty(rs), rs);
          /* As it is written, so that it is a list whatever is in it. */
          let list = () => {
            let ty = random_ty(~depth=1, rs);
            Printf.sprintf(
              "([%s, %s] : [%s])",
              Printf.sprintf("(%s : ?)", exp(~size=0, ty, rs)),
              Printf.sprintf("(%s : ?)", any()),
              print_ty(less(ty, rs)),
            );
          };
          (any(), (list(), list()), random_ty(rs));
        },
        ~print=
          ((v, (vs, us), ty)) =>
            String.concat(~sep="\n", [v, vs, us, print_ty(ty)]),
      ),
      steps_lawfully,
    ),
  );

let random = (~holds=keeps_type, ~speed_level, ~count, name) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name,
      ~count,
      ~max_gen=count * 10,
      QCheck.make(
        rs =>
          exp(~size=1 + below(4, rs), List(random_ty(~depth=1, rs)), rs),
        ~print=Fn.id,
      ),
      holds,
    ),
  );

/* A row on a value holds a type once and no two casts in a row that agree:
   those are one. One on a hole holds a type at most twice, and two that agree
   where the second gives a list less. */
let short_rows = (src: string): bool => {
  let (_, elab) = StandaloneProgram.statics_and_elab(parse(src));
  let count = (row, ty) => List.count(row, ~f=Typ.fast_equal(ty));
  let is_value = (e: Exp.t) =>
    switch (e.term) {
    | Atom(_)
    | ListLit(_)
    | Cons(_)
    | ListConcat(_)
    | Tuple(_) => true
    /* The programs make no other. */
    | _ => false
    };
  let rec apart = (~most, row: list(Typ.t)) =>
    switch (row) {
    | [a, ...[b, ..._] as rest] =>
      (most > 1 || !Typ.is_consistent(Ctx.empty, a, b))
      && count(rest, a) < most
      && apart(~most, rest)
    | [_]
    | [] => true
    };
  rows(Test_Evaluator_Prelude.evaluate(elab))
  |> List.for_all(~f=((operand, row)) =>
       apart(~most=is_value(operand) ? 1 : 2, row)
       || QCheck.Test.fail_reportf(
            "%s\nholds the casts: %s",
            src,
            String.concat(~sep=", ", List.map(row, ~f=Typ.pretty_print)),
          )
     );
};

let random_casts = (~speed_level, ~count, name) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name,
      ~count,
      QCheck.make(cast_often, ~print=Fn.id),
      short_rows,
    ),
  );

let one = src =>
  Alcotest.test_case(src, `Quick, () =>
    Alcotest.(check(bool, "keeps its type", true, keeps_type(src)))
  );

/* What goes wrong before the step is not for it to mend: such a list carries
   more than statics says, or its elements were not cast. */
let lawful = src =>
  Alcotest.test_case(src, `Quick, () =>
    Alcotest.(check(bool, "keeps the law", true, keeps_law(src)))
  );

let tests = (
  "Evaluator.List: random lists keep their types",
  [
    one({|let x : ? = "a" in x :: ([] : [Int])|}),
    one({|(["a"] : [?]) @ ([] : [Int])|}),
    one({|reverse(["a"]) @ ([] : [Int])|}),
    one({|([1] : [Int]) @ (["a"] : [?])|}),
    one({|let f = fun (n : Int) -> ([] : [Int]) in "a" :: (f(1) : [?])|}),
    one({|"a" :: (case ([1] : ?) | _ :: xs => xs | [] => [] end)|}),
    one("case ([0] : [?]) | 0 :: xs => xs | _ => [] end"),
    one("case ([[0], ([] : [?])] : [?]) | [[0], xs] => xs | _ => [] end"),
    one("case group_on_key([1], fun x -> x) | _ :: xs => xs | [] => [] end"),
    one("case to_lvs((a=1)) | _ :: xs => xs | [] => [] end"),
    one("(case to_lvs((a=1)) | _ :: xs => xs | [] => [] end).value"),
    one("zip([1], [])"),
    one("case zip([1], [2]) | _ :: xs => xs | [] => [] end"),
    one("range(1, 0)"),
    one("case range(1, 2) | _ :: xs => xs | [] => [] end"),
    one("enumerate([])"),
    one("case enumerate([1]) | _ :: xs => xs | [] => [] end"),
    one("remove_assoc([], 1)"),
    one("case remove_assoc([(1, 2)], 3) | _ :: xs => xs | [] => [] end"),
    one(
      "case group_on_key([1, 2], fun x -> x) | _ :: xs => xs | [] => [] end",
    ),
    /* The rest of the argument, which may say more than the builtin does */
    one({|"a" :: drop([1], 0)|}),
    one({|["a"] @ drop([1], 0)|}),
    one({|"a" :: tail([1, 2])|}),
    one({|"a" :: drop_while([1], fun _ -> false)|}),
    one({|[drop([1], 0), ["a"]]|}),
    one({|fold_left(["a"], fun (acc, x) -> x :: acc, [1])|}),
    one({|case string_split("", "a") | _ :: xs => xs | [] => [] end|}),
    one({|cons("a", [1])|}),
    one({|cons("a", [] : [Int])|}),
    one({|rev_append(["a"], [1])|}),
    one({|head([cons])("a", [1])|}),
    one(
      {|case ([([0, "bad"] : [?])] : [?]) | [0, x] :: _ => [x] | _ => [] end|},
    ),
    one(
      {|let a : [?] = [[0]] in let b : [?] = [([] : [?])] in
case ([a @ b] : [?]) | [[0], xs] :: _ => xs | _ => [] end|},
    ),
    one(
      {|type S1 = + Box([?]) in let x : ? = Box([]) in
type S2 = + Box([Int]) in case x | Box(ys) => ys | _ => [] end|},
    ),
    one(
      {|type S1 = + Box(String) in let x : ? = Box("bad") in
type S2 = + Box(Int) in case x | Box(y) => [y] | _ => [] end|},
    ),
    one(
      {|type F = + F((?, [?]) -> [?]) in
case F(fun (x, xs) -> x :: xs) | F(g) => g("a", [1]) end|},
    ),
    one(
      {|type S = + Box(Int) in
let xs = (let Box(y) = Box("a" : ?) in [y]) in xs : [Int]|},
    ),
    one(
      {|type S = + Box(Int) in
let xs = (let Box(y) = Box("a" : ?) in [y]) in (fun (zs : [Int]) -> zs)(xs)|},
    ),
    one({|type S = + Box([Int]) in case Box([] : [?]) | Box(ys) => ys end|}),
    one(
      {|type S = + Box([Int]) in case Box(["a"] : [?]) | Box(ys) => ys end|},
    ),
    one(
      {|type S = + Box([Int]) in let b = Box in
case b([] : [?]) | Box(ys) => ys end|},
    ),
    one(
      {|type S = + Box([Int]) in let b : ? = Box in
case (b(["a"]) : S) | Box(ys) => ys end|},
    ),
    one(
      {|type S = + Box([Int]) in
case map([[]] : [?], Box) | Box(ys) :: _ => ys | _ => [] end|},
    ),
    one(
      {|type F = + Box([Int] -> ?) in
case Box(fun (x : [?]) -> x) | Box(f) => [(f : ? -> ?)(["a"])] end|},
    ),
    one(
      {|type S = + Tag(Int) in type F = + Box(S -> ?) in
let bad : ? = (type S2 = + Tag(String) in Tag("bad")) in
case Box(fun (Tag(x : ?)) -> x) | Box(f) => [(f : ? -> ?)(bad)] end|},
    ),
    one(
      {|type S = + Box([?]) in
case Box([1] : [Int]) | Box(xs) =>
let ys = ("a" : ?) :: xs in ys : [Int] end|},
    ),
    one(
      {|type S = + Box([?]) in let b = Box in
case b([1] : [Int]) | Box(xs) =>
let ys = ("a" : ?) :: xs in ys : [Int] end|},
    ),
    one("group_on_key([1], fun x -> x)"),
    one(
      {|case group_on_key([1, "a"] : [?], fun _ -> 1)
| (_, xs) :: _ => xs | _ => [] end|},
    ),
    one("([] : [?]).a"),
    one({|([(a = 1), (a = "x")] : [?]).a|}),
    one(
      {|group_by_label(([(l = "a", j = 1), (l = "a", j = "x")] : [?]), `l`).a|},
    ),
    one({|case ([0, "a"] : [?]) | [0, x] => [x] | _ => [] end|}),
    one({|case ([0, "a"] : [?]) | 0 :: x :: _ => [x] | _ => [] end|}),
    one({|let xs : [?] = (? : [Int]) in ("a" : ?) :: xs|}),
    /* A constructor called by a type that says less, or in part. */
    one(
      {|type S = + A([Int]) in let g : ? -> S = A in
case g(["a"]) | A(xs) => ("b" : ?) :: xs end|},
    ),
    one(
      {|type S = + A(Int) in let g : ? -> S = A in
[case g("a") | A(x) => x end]|},
    ),
    one(
      {|type S = + Box([Int], Int) in let f = Box(["a"] : ?, _) in
case f(0) | Box(xs, _) => xs end|},
    ),
    one(
      {|type S = + Box(Int, Int) in let f = Box("a" : ?, _) in
case f(0) | Box(x, _) => [x] end|},
    ),
    lawful(
      {|type S = + Box([?]) in
let apply = typfun a -> fun (f : [?] -> a) -> f([1]) in
case apply@<S>(Box) | Box(xs) =>
let ys : [Int] = ("a" : ?) :: xs in ys end|},
    ),
    lawful(
      {|type S = + Box([?]) in let f : [Int] -> S = Box in
case f([1]) | Box(xs) => let ys : [Int] = ("a" : ?) :: xs in ys end|},
    ),
    lawful(
      {|type S = + Box([?], Int) in let f = Box([1], _) in
case f(0) | Box(xs, _) => let ys : [Int] = ("a" : ?) :: xs in ys end|},
    ),
    lawful(
      {|module M = { let xs : [?] = [1] } in
let ys : [Int] = ("a" : ?) :: M.xs in ys|},
    ),
    lawful(
      {|module M : { let xs : [?] } = { let xs = [1] } in
let ys : [Int] = M.xs @ [("a" : ?)] in ys|},
    ),
    one({|let xs : ? = [1, "a"] in xs|}),
    one({|([1, "a"] : ?)|}),
    one({|(([1] : [Int]) @ (["a"] : [String]) : ?)|}),
    random_casts(~speed_level=`Quick, ~count=100, "random casts in a row"),
    random_casts(~speed_level=`Slow, ~count=2000, "random casts, more"),
    random_steps(~speed_level=`Quick, ~count=100, "random steps"),
    random_steps(~speed_level=`Slow, ~count=2000, "random steps, more"),
    random(
      ~holds=keeps_law,
      ~speed_level=`Quick,
      ~count=50,
      "a random list, step by step",
    ),
    random(
      ~holds=keeps_law,
      ~speed_level=`Slow,
      ~count=300,
      "a random list, step by step, more",
    ),
    random(~speed_level=`Quick, ~count=100, "a random list"),
    random(~speed_level=`Slow, ~count=2000, "a random list, more"),
  ],
);
