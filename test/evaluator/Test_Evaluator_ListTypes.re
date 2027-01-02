/* A list value keeps the type of its program, and so does a constructor's. The programs build lists by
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

/* Sum types that agree but for `?`, some with a field of one label, and a value
   of one of them that was sent through casts to any: the definitions of S0, S1
   and S2, and the value. */
let constructed = (rs): (string, string) => {
  let f = Printf.sprintf;
  let ty = random_ty(~depth=1, rs);
  let tys = List.init(3, ~f=_ => less(ty, rs));
  let label = below(3, rs) == 0 ? "a=" : "";
  /* Or of a recursive tuple of one label, and of its unrolling */
  let recursive = below(4, rs) == 0;
  let printed =
    List.map(tys, ~f=ty =>
      recursive
        ? List.nth_exn(
            ["R", "(a = R -> Int)", "(a = ? -> Int)"],
            below(3, rs),
          )
        : f("(%s%s)", label, print_ty(ty))
    );
  let decls =
    List.mapi(printed, ~f=(i, ty) =>
      f("type S%d = + N + B(%s, S%d) + L([S%d]) in", i, ty, i, i)
    );
  let rec value = (~size, i) => {
    let part = () => value(~size=size - 1, i);
    switch (size == 0 ? 0 : below(5, rs)) {
    | 0 => "N"
    | 1 => f("L([%s, %s])", part(), part())
    | 2 =>
      let j = below(3, rs);
      f("((%s : S%d) : ?)", value(~size=size - 1, j), j);
    | _ when recursive =>
      let e = below(2, rs) == 0 ? "?" : "(fun (r : R) -> 42)";
      f("B((%s : ?), %s)", e, part());
    | _ => f("B(%s, %s)", exp(~size=1, List.nth_exn(tys, i), rs), part())
    };
  };
  let start = below(3, rs);
  let casts = List.init(1 + below(4, rs), ~f=_ => below(3, rs));
  let sent =
    List.fold(
      casts, ~init=f("(%s : S%d)", value(~size=4, start), start), ~f=(e, i) =>
      below(2, rs) == 0
        ? f("((%s : ?) : S%d)", e, i)
        : f("(fun (x : S%d) -> x)(%s : ?)", i, e)
    );
  (
    (recursive ? "type R = (a = R -> Int) in\n" : "")
    ++ String.concat(~sep="\n", decls)
    ++ "\n",
    sent,
  );
};

/* Any `?` is the same, wherever it comes from. */
let same_unknowns = (continue, ty: Typ.t) =>
  switch (Language.Typ.written_term(ty)) {
  | Unknown(_) => Typ.temp(Unknown(Internal))
  | Parens(t) when Typ.written_unknown(t) => Typ.temp(Unknown(Internal))
  /* Any other type is what its parts are. */
  | _ => continue(ty)
  };

/* `e` with each function in it left out, as a cast wraps it, and any `?` the
   same. */
let plain = (e: Exp.t): Exp.t => {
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
  TermBase.Exp.map_term(~f_exp, ~f_typ=same_unknowns, e);
};

/* A carried type describes every element or constructor argument.
   Casting to it leaves the data alone. As above we compare functions
   opaquely and ignore what a nested list carries. An unfilled item
   contributes no data yet. A cast can seal it out even at this same
   type. In that case also check the exact result of casting the
   container against casting the part on its own. */
let without_unfilled_items =
  TermBase.Exp.map_term(~f_exp=(continue, e: Exp.t) =>
    switch (e.term) {
    | Module(items) =>
      let filled =
        List.filter(items, ~f=(item: Mod.t) =>
          switch (item.term) {
          | EmptyHole
          | MultiHole(_) => false
          | _ => true
          }
        );
      continue({
        ...e,
        term: Module(filled),
      });
    | _ => continue(e)
    }
  );

/* Stored evidence can demand a member whose projection was guarded.
   The same cast would succeed if the module had not crossed an unknown. */
let waits_for_guard = (before: Exp.t, after: Exp.t, ty) =>
  switch (before.term, after.term) {
  | (Asc({ term: Module(items), _ }, guard), Asc(v, t)) =>
    Typ.written_any_module(guard)
    && Exp.fast_equal(before, v)
    && Typ.fast_equal(ty, t)
    && (
      switch (Typ.written_term(t)) {
      | Sig(s) =>
        Final.fits_signature(items, s)
        && !Final.fits_signature(~known=[], items, s)
      | _ => false
      }
    )
  /* Only a guard can restrict access to a member this way. */
  | _ => false
  };

let passes = (~inside, e: Exp.t, ty: Typ.t): bool => {
  let before = plain(e);
  let after = plain(Ascriptions.cast(e, ty));
  Exp.fast_equal_ignoring_list_types(before, after)
  || (
    Exp.fast_equal(without_unfilled_items(before), after)
    || waits_for_guard(before, after, ty)
  )
  && Option.exists(inside(), ~f=v => Exp.fast_equal(after, plain(v)));
};

/* Cast each part without the shortcut for data already at the type.
   A list or constructor asks its parts for what the two types say together.
   The generated sums agree, but a list inside can have a conflicting type. */
let rec cast_each_part = (d: Exp.t, ty: Typ.t): Exp.t => {
  let (term, rewrap) = Exp.unwrap(d);
  let of_entry = (entry, ty) =>
    TupleEntry.map(cast_each_part(_, TupleEntry.value(ty)), entry);
  switch (term, Typ.written_term(Ascriptions.head_of(ty))) {
  | (
      Ap(
        dir,
        { term: Constructor(name, Some(Some(schema))), _ } as con,
        arg,
      ),
      Sum(ctrs),
    ) =>
    switch (Typ.written_term(schema), ConstructorMap.get_entry(name, ctrs)) {
    | (Arrow(own, _), Some(Some(ty))) =>
      let ty = Typ.meet(Ctx.empty, own, ty) |> Option.value(~default=ty);
      Ap(dir, con, cast_each_part(arg, ty)) |> rewrap;
    /* It is not of the sum, or takes nothing there. */
    | _ => Ascriptions.cast(d, ty)
    }
  | (Tuple(es), Prod(tys)) when List.length(es) == List.length(tys) =>
    Tuple(List.map2_exn(es, tys, ~f=of_entry)) |> rewrap
  | (ListLit((es, own)), List(written)) =>
    switch (Typ.meet(Ctx.empty, own, written)) {
    | None => Asc(d, ty) |> Exp.fresh
    | Some(met) =>
      ListLit((List.map(es, ~f=cast_each_part(_, met)), met)) |> rewrap
    }
  /* It has no parts that are cast each by itself. */
  | _ => Ascriptions.cast(d, ty)
  };
};

/* The lists and applied constructors in `e`, a program on its way or its value,
   that break the law with an element or an argument that is a value. */
let bad_parts = (e: Exp.t): list(Exp.t) => {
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
      let inside = (v, ()) => {
        let one = Exp.fresh(ListLit(([v], ty)));
        switch (Exp.term_of(Ascriptions.cast(one, Typ.temp(List(ty))))) {
        | ListLit(([v], _)) => Some(v)
        | _ => None
        };
      };
      if (List.exists(es, ~f=e =>
            is_final(e) && !passes(~inside=inside(e), e, ty)
          )) {
        found := [e, ...found^];
      };
      continue(e);
    | Ap(_, { term: Constructor(_, Some(Some(schema))), _ }, arg) =>
      switch (Typ.written_term(schema)) {
      | Arrow(ty, sum) =>
        let inside = () =>
          switch (Exp.term_of(Ascriptions.cast(e, sum))) {
          | Ap(_, _, v) => Some(v)
          | _ => None
          };
        if (is_final(arg) && !passes(~inside, arg, ty)) {
          found := [e, ...found^];
        };
      | _ => ()
      };
      continue(e);
    /* Any other form carries no type of its parts. */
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

let keeps_type = (src: string): bool => {
  let uexp = AtOnce.exp(src);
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
    switch (bad_parts(value)) {
    | [_, ..._] => fail("an element is not of the type its list carries")
    | [] when is_unsettled(value) => fail("a list has no type yet")
    | [] =>
      switch (value.term, Statics.Map.ty_of(Exp.rep_id(value), value_map)) {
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

/* A value sent through any casts, each of its type, behind `?`, or a
   non-contractive recursive type `R`. */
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
  let with_loop = below(4, rs) == 0;
  /* Returning to the same target a third time tests the bound on
     a hole. Alternate incompatible targets so no adjacent pair merges. */
  let (operand, targets) =
    if (below(4, rs) == 0) {
      let first = below(2, rs);
      ("?", List.init(5, ~f=i => (first + i) % 2 == 0 ? "Int" : "String"));
    } else {
      let tys =
        List.init(1 + below(3, rs), ~f=_ =>
          with_loop && below(2, rs) == 0 ? "R" : print_ty(random_ty(rs))
        );
      (
        operand,
        List.init(1 + below(8, rs), ~f=_ =>
          List.nth_exn(tys, below(List.length(tys), rs))
        ),
      );
    };
  let body =
    List.fold(targets, ~init=operand, ~f=(e, ty) => {
      below(2, rs) == 0
        ? Printf.sprintf("((%s : %s) : ?)", e, ty)
        : Printf.sprintf("(fun (x : %s) -> (x : ?))(%s : ?)", ty, e)
    });
  with_loop ? "type R = R in\n" ++ body : body;
};

/* Every list on the way to the value of `src` keeps the law too. */
let keeps_law = (src: string): bool => {
  let (info_map, elab) =
    StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  let rec go = (~fuel, e) =>
    switch (bad_parts(e)) {
    | [bad, ..._] =>
      QCheck.Test.fail_reportf(
        "a part does not pass the type that is carried for it: %s\nin: %s\nof: %s",
        QCheck_Util.show_core_exp(bad),
        QCheck_Util.show_core_exp(e),
        src,
      )
    | [] when fuel == 0 =>
      QCheck.Test.fail_reportf("keeps_law exceeded the step limit: %s", src)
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
        | None =>
          QCheck.Test.fail_reportf(
            "keeps_law could not take an offered step: %s",
            src,
          )
        }
      | AvailableSteps([]) => true
      }
    };
  switch (Haz3lcore.ErrorPrint.all(info_map)) {
  | [_, ..._] => QCheck.assume_fail()
  | [] =>
    go(~fuel=1000, elab)
    && go(~fuel=1000, Test_Evaluator_Prelude.evaluate(elab))
  };
};

/* `v :: vs` and `vs @ us` of values that were made at any types. The step gives
   the type it is told, not one that a list came with. */
let steps_lawfully = ((v, (vs, us), ty)): bool => {
  open IdTagged.FreshGrammar;
  let value = src =>
    Test_Evaluator_Prelude.evaluate(
      snd(StandaloneProgram.statics_and_elab(AtOnce.exp(src))),
    );
  let ty = Test_Statics_Prelude.parse_typ(print_ty(ty));
  let keeps = (what, e) => {
    let list = Test_Evaluator_Prelude.evaluate(e);
    switch (list.term) {
    | ListLit((_, ty'))
        when
          Language.Typ.fast_equal(ty, ty') && List.is_empty(bad_parts(list)) =>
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
let steps = (rs): (string, (string, string), ty) => {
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
};

/* Each type variable by its written name. Statics names one by the place that
   binds it, and two programs bind `R` at two places. */
let named_as_written = (e: Exp.t): Exp.t => {
  let written = x => TyVar.of_written(TyVar.written(x));
  let f_typ = (continue, ty: Typ.t) =>
    switch (Language.Typ.written_term(ty)) {
    | Var(x) => Language.Typ.with_term(ty, Var(written(x)): Typ.term)
    /* No other type is a name. */
    | _ => continue(ty)
    };
  let f_tpat = (continue, tp: TPat.t) =>
    switch (tp.term) {
    | Var(x) => {
        ...tp,
        term: (Var(written(x)): TPat.term),
      }
    /* No other binder is a name. */
    | _ => continue(tp)
    };
  TermBase.Exp.map_term(~f_typ, ~f_tpat, e);
};

/* A cast of a value to any of the types gives what it gives with no shortcut.
   What types the constructors carry is not compared, nor where a `?` in the type
   of a failed cast came from. */
let casts_as_each_part = ((types, src): (string, string)): bool => {
  let value = src =>
    Test_Evaluator_Prelude.evaluate(
      snd(StandaloneProgram.statics_and_elab(AtOnce.exp(types ++ src))),
    );
  let without_types =
    TermBase.Exp.map_term(~f_exp=(continue, e: Exp.t) =>
      switch (e.term) {
      | Constructor(name, _) =>
        IdTagged.FreshGrammar.Exp.constructor(name, None)
      /* Nothing else is a constructor. */
      | _ => continue(e)
      }
    );
  /* A part that never runs, as a branch of a stuck `if`, keeps its casts until it
     does. Casting the part takes them already. So they are taken on both sides. */
  let with_casts_taken =
    TermBase.Exp.map_term(~f_exp=(continue, e: Exp.t) => {
      let e = continue(e);
      switch (e.term) {
      | Asc(_) => Ascriptions.transition_multiple(e)
      /* Nothing else is a cast. */
      | _ => e
      };
    });
  let compared = e =>
    without_types(with_casts_taken(e))
    |> named_as_written
    |> TermBase.Exp.map_term(~f_typ=same_unknowns);
  let v = value(src);
  List.for_all(
    ["S0", "S1", "S2"],
    ~f=name => {
      let ty =
        switch (casts(value("(? : " ++ name ++ ")"))) {
        | [ty] => ty
        | _ => QCheck.Test.fail_reportf("no type %s", name)
        };
      let (shortcut, each) = (
        Ascriptions.cast(v, ty),
        cast_each_part(v, ty),
      );
      Exp.fast_equal_ignoring_list_types(compared(shortcut), compared(each))
      || QCheck.Test.fail_reportf(
           "%s\nat %s is: %s\nand each part cast: %s",
           QCheck_Util.show_core_exp(v),
           name,
           QCheck_Util.show_core_exp(shortcut),
           QCheck_Util.show_core_exp(each),
         );
    },
  );
};

/* A hole, a function or a constructor sent through casts to a recursive type S
   and a recursive type function T of its form, whose argument grows with each
   unrolling. However far the two are unrolled, a new instance comes up. */
let growing = (rs): string => {
  let f = Printf.sprintf;
  let one = xs => List.nth_exn(xs, below(List.length(xs), rs));
  let form = below(5, rs);
  /* A recursive type is made of its next instance, and says something of a list. */
  let made = (next, list) =>
    switch (form) {
    | 0 => f("(%s, %s)", next, list)
    | 1 => f("(%s, %s)", list, next)
    | 2 => f("Int -> (%s, %s)", next, list)
    | 3 => f("(%s, %s) -> Int", next, list)
    | _ => f("+ N + C(%s) + D(%s)", next, list)
    };
  let grown = one(["T(T(a))", "T([a])", "T((a, a))", "T(Int -> a)"]);
  let list = () => one(["[Int]", "[?]", "[(Int, ?)]"]);
  let types =
    f(
      "type T(a) = %s in type S = %s in\n",
      made(grown, one(["[a]", list()])),
      made("S", list()),
    );
  let ty = () => one(["S", "T(Bool)", "T(?)", "T([Int])"]);
  let casts = List.init(2 + below(3, rs), ~f=_ => ty());
  let under = one(["%", "? -> %", "% -> ?", "[%]", "(Int, %)"]);
  let operand = form == 4 ? one(["?", "C(?)", "D([])"]) : "?";
  let start =
    switch (under) {
    | "? -> %"
    | "% -> ?" => "(fun x -> ?)"
    | "[%]" => f("[%s]", operand)
    | "(Int, %)" => f("(1, %s)", operand)
    | _ => operand
    };
  let type_of = ty =>
    String.substr_replace_all(under, ~pattern="%", ~with_=ty);
  types
  ++ List.fold(casts, ~init=start, ~f=(e, ty) =>
       f("((%s : ?) : %s)", e, type_of(ty))
     );
};
let comes_to_an_end = (src: string): bool => {
  let (_, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  ignore(Test_Evaluator_Prelude.evaluate(elab): Exp.t);
  true;
};

/* A value sent through types that are a recursive tuple of one label, or its
   unrolling, or hold one: by itself, and in a constructor of sums that hold those
   types. What it is in the end is looked at, or called if it is a function. A
   value is lifted into such a tuple at both. */
let lifted_in_constructor = (rs): (string, string) => {
  let f = Printf.sprintf;
  let one = xs => List.nth_exn(xs, below(List.length(xs), rs));
  let field = () => one(["R", "R", "(a = R -> Int)", "(a = ? -> Int)", "?"]);
  let at = (hold, ty) =>
    String.substr_replace_all(hold, ~pattern="%", ~with_=ty);
  let (hold, values, use) =
    one([
      ("%", ["?", "g", "(a = g)"], "x"),
      ("(Int, %)", ["(1, ?)", "(1, g)"], "x"),
      ("[%]", ["[?]", "[g, ?]", "[]"], "x"),
      (
        "% -> Int",
        [
          "(fun (r : R) -> r.a(r))",
          "(fun (r : (a = R -> Int)) -> r.a(r))",
          "(fun r -> 1)",
        ],
        "(x : ?)(g)",
      ),
      ("Int -> %", ["(fun n -> ?)", "(fun n -> g)"], "(x : ?)(1)"),
    ]);
  let value = one(values);
  let tys = List.init(2 + below(3, rs), ~f=_ => at(hold, field()));
  let sent = (value, name) =>
    List.foldi(tys, ~init=value, ~f=(i, e, ty) =>
      f("((%s : ?) : %s)", e, name(i, ty))
    );
  let sums =
    List.mapi(tys, ~f=(i, ty) => f("type S%d = + C(%s) + N in\n", i, ty));
  let before = "type R = (a = R -> Int) in\nlet g : ? = fun (r : R) -> 42 in\n";
  (
    before
    ++ String.concat(sums)
    ++ f(
         "case %s | C(x) => %s | N => ? end",
         sent(f("(C(%s : ?) : S0)", value), (i, _) => f("S%d", i)),
         use,
       ),
    before ++ f("let x = %s in %s", sent(value, (_, ty) => ty), use),
  );
};

/* A value of a sum type sent through others, which hold, in a variant that the
   value is not of, a recursive tuple of one label or its unrolling; and the same
   where that variant holds an `Int`, which changes nothing. */
let beside_lifted = (rs): (string, string) => {
  let f = Printf.sprintf;
  let one = xs => List.nth_exn(xs, below(List.length(xs), rs));
  let value = one(["N", "D(1)", "D(?)"]);
  let sums =
    List.init(2 + below(3, rs), ~f=_ =>
      (
        one(["R", "(a = R -> Int)", "(a = ? -> Int)"]),
        one(["D(Int)", "D(?)", "D(String)", "D(Int)", "D(?)", "?"]),
        one(["N", "N", "N", "M"]),
      )
    );
  let program = held =>
    "type R = (a = R -> Int) in\n"
    ++ String.concat(
         List.mapi(sums, ~f=(i, (c, d, n)) =>
           f("type S%d = + C(%s) + %s + %s in\n", i, held(c), d, n)
         ),
       )
    ++ List.foldi(sums, ~init=value, ~f=(i, e, _) =>
         f("((%s : ?) : S%d)", e, i)
       );
  (program(c => c), program(_ => "Int"));
};

/* The same but for the types of a cast that has failed around the whole */
let same_within = (v: Exp.t, other: Exp.t): bool =>
  switch (v.term, other.term) {
  | (Asc(v, _), Asc(other, _)) =>
    String.equal(
      QCheck_Util.show_core_exp(DHExp.strip_ascriptions(v)),
      QCheck_Util.show_core_exp(DHExp.strip_ascriptions(other)),
    )
  /* No cast has failed there, or one of the two has. */
  | _ =>
    String.equal(
      QCheck_Util.show_core_exp(v),
      QCheck_Util.show_core_exp(other),
    )
  };

/* A type function sent through two types of its result, each with its variable in
   it, and applied; and the same with that type written instead, so that no cast
   is to a variable. */
let instantiated = (rs): (string, string) => {
  let f = Printf.sprintf;
  let rec ty = (~depth) =>
    switch (below(depth == 0 ? 4 : 7, rs)) {
    | 0 => "Int"
    | 1 => "?"
    | 2
    | 3 => "%"
    | 4 => f("(%s, %s)", ty(~depth=depth - 1), ty(~depth=depth - 1))
    | _ => f("[%s]", ty(~depth=depth - 1))
    };
  let (first, last) = (ty(~depth=2), ty(~depth=2));
  let at = print_ty(random_ty(~depth=1, rs));
  let body = exp(~size=1, random_ty(rs), rs);
  let with_ = (name, ty) =>
    String.substr_replace_all(ty, ~pattern="%", ~with_=name);
  (
    f(
      "let f : ? = ((typfun b -> (%s : ?)) : poly b -> %s) in\nlet f : poly a -> %s = f in f@<%s>",
      body,
      with_("b", first),
      with_("a", last),
      at,
    ),
    f(
      "(((%s : ?) : %s) : ?) : %s",
      body,
      with_(at, first),
      with_(at, last),
    ),
  );
};
let gives_the_same =
    (~same=Exp.fast_equal, (src, other): (string, string)): bool => {
  let value = src =>
    Test_Evaluator_Prelude.evaluate(
      snd(StandaloneProgram.statics_and_elab(AtOnce.exp(src))),
    );
  let (v, other) = (value(src), value(other));
  same(named_as_written(plain(v)), named_as_written(plain(other)))
  || QCheck.Test.fail_reportf(
       "is: %s\nand the other: %s",
       QCheck_Util.show_core_exp(v),
       QCheck_Util.show_core_exp(other),
     );
};
/* A value sent through types that agree with it, and some that lift a part of it
   into a tuple of one label or give its lists less: in a row, as ascriptions, as
   the parameter and result types of a function (symmetric, result-only, or
   higher-order contravariant), and by one `let` after the other, so that each
   cast is of a value that has taken those before it. */
let in_a_row = (rs): (string, string) => {
  let f = Printf.sprintf;
  let one = xs => List.nth_exn(xs, below(List.length(xs), rs));
  let base = random_ty(~depth=1, rs);
  let (hold, value_tmpl) =
    one([
      ("%", "%"),
      ("[%]", "[%]"),
      ("[%]", "[]"),
      ("(Int, %)", "(1, %)"),
    ]);
  let at = (hold, part) =>
    String.substr_replace_all(hold, ~pattern="%", ~with_=part);
  let value = at(value_tmpl, exp(~size=0, base, rs));
  /* Two or three types by turns, as those that agree are one: what was lifted at
     the one label is lifted again at the other. */
  let turns =
    List.map([print_ty(less(base, rs)), "(a=?)", "(b=?)"], ~f=at(hold))
    |> List.permute(~random_state=Random.State.make([|below(1000, rs)|]))
    |> List.take(_, 2 + below(2, rs));
  let row =
    List.init(4 + below(3, rs), ~f=i =>
      List.nth_exn(turns, i % List.length(turns))
    );
  let casts = (~init) => List.fold(~init, ~f=f("((%s : ?) : %s)"));
  /* Bind the input before either chain. A function parameter type can
     otherwise turn [1] into [(a=1)] before the first cast. */
  let start = value => f("let x : ? = %s in\n", value);
  let one_by_one = (value, row) =>
    start(value)
    ++ String.concat(List.map(row, ~f=f("let x : ? = (x : %s) in\n")))
    ++ "x";
  let concrete =
    fun
    | Hole => Int
    /* Keep the chosen outer shape whenever there is one. */
    | ty => ty;
  switch (below(5, rs)) {
  | 0 => (start(value) ++ casts(row, ~init="x"), one_by_one(value, row))
  | 1 =>
    /* Asymmetric result-only casts on a function: body casts run directly on
       the uncast argument, without parameter casts masking middle drops. */
    let non_hole = concrete(base);
    let asym_turns = List.map(["(a=?)", print_ty(non_hole)], ~f=at(hold));
    let off = below(2, rs);
    let asym_row =
      List.init(3 + below(3, rs), ~f=i =>
        List.nth_exn(asym_turns, (i + off) % List.length(asym_turns))
      );
    let asym_value = at(value_tmpl, exp(~size=0, non_hole, rs));
    (
      start(asym_value)
      ++ f(
           "(%s)(x)",
           casts(
             List.map(asym_row, ~f=ty => f("(? -> %s)", ty)),
             ~init="(fun x -> x)",
           ),
         ),
      one_by_one(asym_value, asym_row),
    );
  | 2 =>
    /* Each cast on the returned function casts its parameter in reverse
       order. Observe the element type the argument list keeps. */
    let elem = concrete(random_ty(~depth=1, rs));
    let arg_ty = List(elem);
    let less_ty = List(Hole);
    let ho_row =
      below(2, rs) == 0
        ? [print_ty(less_ty), print_ty(arg_ty)]
        : [print_ty(arg_ty), print_ty(less_ty)];
    let list_val = exp(~size=0, arg_ty, rs);
    (
      f(
        "(%s)(1)(%s : ?)",
        casts(
          List.map(ho_row, ~f=ty => f("(? -> (%s -> ?))", ty)),
          ~init="(fun (_ : ?) -> (fun (xs : ?) -> xs))",
        ),
        list_val,
      ),
      f(
        "let f : ? = (fun (xs : ?) -> xs) in\n%sf(%s : ?)",
        String.concat(
          List.map(ho_row, ~f=f("let f : ? = (f : %s -> ?) in\n")),
        ),
        list_val,
      ),
    );
  /* Cast both sides of the identity function. */
  | _ => (
      start(value)
      ++ f(
           "(%s)(x)",
           casts(
             List.map(row, ~f=ty => f("(%s -> %s)", ty, ty)),
             ~init="(fun x -> x)",
           ),
         ),
      one_by_one(value, List.rev(row) @ row),
    )
  };
};
/* The same as shown, a recursive type and its unrolling counted as one, which
   they are. A value keeps the first that it was cast to. */
let same_unrolled = (v, other) => {
  let show = v =>
    String.substr_replace_all(
      QCheck_Util.show_core_exp(v),
      ~pattern="(a=(rec R -> (a=R -> Int)) -> Int)",
      ~with_="(rec R -> (a=R -> Int))",
    );
  String.equal(show(v), show(other));
};
let random_list = (rs): string =>
  exp(~size=1 + below(4, rs), List(random_ty(~depth=1, rs)), rs);

/* A row on a value holds a type once and no two casts in a row that agree:
   those are one. One on a hole holds a type at most twice. */
let short_rows = (src: string): bool => {
  let (_, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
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
      !Typ.is_consistent(Ctx.empty, a, b)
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

/* Only fillable labels leave these comparisons waiting. Other conflicts
   mark the equality itself. Comparable lists answer by their lengths. */
let compares = (~equal=true, ~open_labels=false, src) => {
  let (map, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  if (!List.is_empty(Haz3lcore.ErrorPrint.all(map))) {
    QCheck.Test.fail_reportf("ill-typed: %s", src);
  };
  switch (Test_Evaluator_Prelude.evaluate(elab).term) {
  | Atom(Bool(b)) when Bool.equal(b, equal) => true
  | BinOp(Poly(Equals), _, _) when open_labels => false
  | DynamicErrorHole({ term: BinOp(Poly(Equals), _, _), _ }, Incomparable)
      when !open_labels =>
    false
  /* A failure elsewhere cannot explain the comparison. */
  | _ => QCheck.Test.fail_reportf("unexpected comparison result: %s", src)
  };
};

let empty = ty => "([] : [" ++ ty ++ "])";
let compare_pair = (~prefix="", wrap, (left, right)) => {
  let operand = ty => "(" ++ wrap(ty) ++ " : ?)";
  compares(prefix ++ operand(left) ++ " == " ++ operand(right));
};

/* Distinct label holes can be filled differently, even on empty lists. */
let independent_labels = ty => {
  let compares = compares(~open_labels=true);
  let operand = l => empty("(" ++ l ++ "=" ++ ty ++ ")");
  let answer = (a, b) => compares(operand(a) ++ " == " ++ operand(b));
  let applied = empty("T(?=" ++ ty ++ ")");
  !answer("?", "?")
  && !answer("a", "?")
  && answer("a", "a")
  && !compares("type T(a)=a in " ++ applied ++ " == " ++ applied);
};

/* Empty lists compare exactly when None at the same two types compares. */
let empty_like_none = pair => {
  let none = compare_pair(ty => "None@<" ++ ty ++ ">", pair);
  let list = compare_pair(empty, pair);
  let weakened = compare_pair(ty => "(" ++ empty(ty) ++ " : [?])", pair);
  let applied =
    compare_pair(
      ~prefix="let forget = typfun a -> fun (xs : [a]) -> (xs : [?]) in ",
      ty => "forget@<" ++ ty ++ ">([])",
      pair,
    );
  Bool.equal(list, none)
  && Bool.equal(applied, none)
  && Bool.equal(weakened, none)
  || QCheck.Test.fail_reportf(
       "None compares: %b, []: %b, [] through [?]: %b, polymorphic: %b",
       none,
       list,
       weakened,
       applied,
     );
};

/* An unknown payload and an earlier matching pair cannot hide a conflict. */
let nested_comparison = ((left, right) as pair) => {
  let direct = compare_pair(empty, pair);
  let applied =
    compare_pair(
      ~prefix="type S = + A(?) in ",
      ty => "A(Some(" ++ empty(ty) ++ "))",
      pair,
    );
  let three =
    compares(
      ~equal=false,
      Printf.sprintf(
        "let a : ? = %s in let b : ? = %s in [a, a] == [b]",
        empty(left),
        empty(right),
      ),
    );
  Bool.equal(direct, applied)
  && Bool.equal(direct, three)
  || QCheck.Test.fail_reportf(
       "direct: %b, A(Some([])): %b, three inner lists: %b",
       direct,
       applied,
       three,
     );
};

/* A cast that moves or adds a field inside nonempty data agrees
   with constructing that data in the target shape. */
let nested_fields = rs => {
  let rec inside = (depth, (value, ty, expected)) =>
    if (depth == 0) {
      (
        Printf.sprintf("([%s] : ?) : [%s]", value, ty),
        "[" ++ expected ++ "]",
      );
    } else {
      let list = below(2, rs) == 0;
      let labeled = below(2, rs) == 0;
      let wrap = (x, extra) =>
        list ? "[" ++ x ++ "]" : "(" ++ x ++ ", " ++ extra ++ ")";
      let extra = labeled ? "side=true" : "true";
      inside(
        depth - 1,
        (
          wrap(value, extra),
          wrap(ty, labeled ? "?" : "Bool"),
          wrap(expected, extra),
        ),
      );
    };
  inside(
    1 + below(3, rs),
    below(2, rs) == 0
      ? ("(a=1,b=true)", "(b=Bool,a=Int)", "(b=true,a=1)")
      : ("1", "(x=Int)", "(x=1)"),
  );
};

/* Hiding a literal's type cannot change whether its list compares with []. */
let hidden_element = ((value, ty)) => {
  let compare = x =>
    compares(
      ~equal=false,
      Printf.sprintf(
        "let x : ? = %s in ([%s] : ?) == (%s : ?)",
        value,
        x,
        empty(ty),
      ),
    );
  Bool.equal(compare(value), compare("x"));
};

/* What the laws are tried on */
let source = QCheck.make(~print=Fn.id);
let two_programs =
  QCheck.make(~print=((src, other)) => src ++ "\nand " ++ other);
/* The label law needs two independent copies of the same type to compare. */
let comparable_type = rs => print_ty(random_ty(rs));
let element_type =
  source(rs =>
    switch (below(6, rs)) {
    | 0 => "{ let x : Int -> Int; ? }"
    | 1 => "{ let x : Int; ? }"
    | _ => comparable_type(rs)
    }
  );
let types_and_value =
  QCheck.make(constructed, ~print=((types, src)) => types ++ src);

/* Filling opposite holes in a pair agrees with one complete cast at equality and on the next cast. */
let complementary_casts = ((a, b, other)) => {
  let pair = (x, y) => "(" ++ x ++ ", " ++ y ++ ")";
  let check = (first, second, probe) => {
    let direct = empty(pair(a, b));
    let split =
      Printf.sprintf("let xs : ? = %s in (xs : [%s])", empty(first), second);
    /* Bind the finished list before asking for another cast. Adjacent
       casts can coalesce before either one has been applied. */
    let use = (xs, body) =>
      Printf.sprintf("let ys : ? = %s in %s", xs, body);
    let cast = xs => use(xs, "ys : [" ++ probe ++ "]");
    let equal = xs =>
      compares(use(xs, "ys == (" ++ empty(probe) ++ " : ?)"));
    Bool.equal(equal(direct), equal(split))
    && gives_the_same((direct, split))
    && gives_the_same((cast(direct), cast(split)))
    || QCheck.Test.fail_reportf(
         "complementary_casts: %s then %s against %s",
         first,
         second,
         probe,
       );
  };
  check(pair(a, "?"), pair("?", b), pair(other, b))
  && check(pair("?", b), pair(a, "?"), pair(a, other));
};

let law = QuickAndSlow.law;

let incomparable = (~ignore_constructor_types=?, expected, src) =>
  Test_Evaluator_Prelude.evaluation_test(
    ~ignore_constructor_types?,
    src,
    IdTagged.FreshGrammar.Exp.dynamic_error_hole(
      AtOnce.exp(expected),
      Incomparable,
    ),
    Test_Evaluator_Prelude.elaborate(AtOnce.exp(src)),
  );

let cast_result = (~marked=false, (expected, src)) =>
  Alcotest.test_case(
    src,
    `Quick,
    () => {
      let (info, elab) =
        StandaloneProgram.statics_and_elab(AtOnce.exp(src));
      Alcotest.(
        check(
          int,
          "static errors",
          0,
          List.length(Haz3lcore.ErrorPrint.all(info)),
        )
      );
      Test_Evaluator_Prelude.stepper_agrees(src);
      Test_Evaluator_Prelude.evaluation_test(
        src,
        marked
          ? IdTagged.FreshGrammar.Exp.dynamic_error_hole(
              AtOnce.exp(expected),
              Incomparable,
            )
          : AtOnce.exp(expected),
        elab,
      );
    },
  );

let tests = (
  "Evaluator.List: random lists keep their types",
  Test_Evaluator_Casts.mixed_cast_law(
    ~in_list=true,
    "A list of mixed tuples cast through ? agrees with its annotation and waits for a missing label",
  )
  @ List.map(
      ~f=cast_result(~marked=false),
      [
        ("[(a=1,(b=2))]", "([(a=1,2)] : ?) : [(?,(b=Int))]"),
        ("false", "[? : Int] == ([] : [Int])"),
        ("false", "([] : [Int]) == [? : Int]"),
        ("false", "[? : [Int]] == ([] : [[Int]])"),
        ("false", "([] : [[Int]]) == [? : [Int]]"),
        ("[? : [Int]] == [[]]", "[? : [Int]] == [[] : [Int]]"),
        ("[? : [Int]] == []", "([? : [Int]] : ?) == (([] : [[Bool]]) : ?)"),
        ("[? : Int] == [1]", "[? : Int] == [1]"),
        ("[? : Int] == []", "([? : Int] : ?) == (([] : [Bool]) : ?)"),
        ("[[(a=1)]]", "([[1]]:?):[[(a=Int)]]"),
        ("(b=2,a=[[(v=1)]])", "((a=[[1]],b=2):?):(b=Int,a=[[(v=Int)]])"),
        (
          "[(b=true,a=1)]",
          "let x : (a=Int, ?) = (a=1, b=true) in ([x] : ?) : [(b=Bool, a=Int)]",
        ),
        ("[[1], []] : [[(a=Int)]]", "([[1], []] : ?) : [[(a=Int)]]"),
        (
          "[[(a=1, b=2)], []] : [[(b=Int, a=Int)]]",
          "([[(a=1, b=2)], []] : ?) : [[(b=Int, a=Int)]]",
        ),
        ("[] : [(Bool, ?)]", "(([]:[(Int,{})]):?):[(?,{?})]:[(Bool,?)]"),
        ("[((b=2,a=1),3)]", "([((a=1,b=2),3)]:?):[((b=Int,a=Int),Int)]"),
        ("[[(b=2,a=1)]]", "([[(a=1,b=2)]]:?):[[(b=Int,a=Int)]]"),
        ("[((x=1),true)]", "([(1,true)]:?):[((x=Int),Bool)]"),
        ("[(a=(b=1))]", "([(a=1)]:?):[(a=(b=Int))]"),
        ("[(b=2,a=1)]", "([(a=1,b=2)]:?):[(b=Int,a=Int)]"),
        (
          "[(b=true,a=1)] : [(b=Int,a=Int)]",
          "let x : ? = [(a=1,b=true)] in let y : ? = x : [(b=?,a=Int)] in y : [(b=Int,a=Int)]",
        ),
      ],
    )
  @ [
    cast_result(
      ~marked=true,
      ("[true] == []", "let x : ? = true in ([x] : ?) == (([] : [Int]) : ?)"),
    ),
    cast_result(
      ~marked=true,
      ("[] == []", "let x:[(?,{?})]=[]:[(Int,?)] in x==([]:[(Bool,?)]:?)"),
    ),
    Alcotest.test_case(
      "Only repeated tags contribute payload evidence",
      `Quick,
      () => {
        let value = e =>
          Test_Evaluator_Prelude.parse_and_evaluate(
            "type S = + A(?) + B(?) in " ++ e,
          );
        let a = value("A([A([] : [Int]), A([] : [Bool])])");
        let b = value("B(0)");
        Alcotest.(
          check(bool, "unmatched tag", true, FinalOps.comparable(a, b))
        );
        Alcotest.(
          check(bool, "matched tag", false, FinalOps.comparable(a, a))
        );
      },
    ),
    Alcotest.test_case(
      "Shared subtrees need one check per group",
      `Quick,
      () => {
        let depth = 6;
        let prefix = "type T = + Leaf + Node(T,T) in let x = Leaf in ";
        /* Evaluator.finish gives every occurrence a fresh id. Build
           the shared value from one evaluated node before counting. */
        let tree =
          switch (
            Test_Evaluator_Prelude.parse_and_evaluate(prefix ++ "Node(x,x)").
              term
          ) {
          | Ap(dir, node, { term: Tuple([entry, _]), _ }) =>
            let rec grow = (n, x) =>
              n == 0
                ? x
                : grow(
                    n - 1,
                    IdTagged.FreshGrammar.Exp.(ap(dir, node, tuple([x, x]))),
                  );
            grow(depth, TupleEntry.value(entry));
          /* Only the applied binary constructor supplies the template. */
          | _ => Alcotest.fail("expected a Node with two leaves")
          };
        let calls = ref(0);
        Alcotest.(
          check(
            bool,
            "comparable",
            true,
            DHExp.ty_comparable(~on_group=_ => incr(calls), tree, tree),
          )
        );
        /* Each level contributes a constructor and its argument pair.
           All leaves are the same group. */
        Alcotest.(check(int, "constructor tree", 2 * depth + 1, calls^));
        let rec pairs = (n, x) =>
          n == 0 ? x : pairs(n - 1, IdTagged.FreshGrammar.Exp.tuple([x, x]));
        let make_list = xs =>
          IdTagged.FreshGrammar.Exp.list_lit(
            ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
            xs,
          );
        let x = pairs(depth, IdTagged.FreshGrammar.Exp.int(0));
        calls := 0;
        Alcotest.(
          check(
            bool,
            "tuple list",
            true,
            DHExp.ty_comparable(
              ~on_group=_ => incr(calls),
              make_list([x]),
              make_list([]),
            ),
          )
        );
        /* The lists themselves, one pair per level and the integer. */
        Alcotest.(check(int, "tuple tree", depth + 2, calls^));
        let rec lists = (n, x) =>
          n == 0 ? x : lists(n - 1, make_list([x, x]));
        let x = lists(depth, IdTagged.FreshGrammar.Exp.int(0));
        let largest = ref(0);
        Alcotest.(
          check(
            bool,
            "nested lists",
            true,
            DHExp.ty_comparable(
              ~on_group=size => largest := max(largest^, size),
              make_list([x]),
              make_list([]),
            ),
          )
        );
        /* Each level has one shared row of two elements. Even when
           counted twice it contributes at most four values. */
        Alcotest.(check(bool, "bounded group size", true, largest^ <= 4));
        let hole = Test_Evaluator_Prelude.parse_and_evaluate("[? : Int]");
        Alcotest.(
          check(
            bool,
            "a repeated hole still has peers",
            false,
            DHExp.ty_comparable(
              make_list([hole, hole, hole]),
              make_list([]),
            ),
          )
        );
        let src =
          prefix
          ++ String.concat(List.init(16, ~f=_ => "let x = Node(x,x) in "))
          ++ "[x,x] == [x]";
        Alcotest.(
          check(bool, "different lengths", true, compares(~equal=false, src))
        );
      },
    ),
    Alcotest.test_case(
      "List casts keep evidence through holes",
      `Quick,
      () => {
        let check = Test_Evaluator_Prelude.parse_and_evaluate_test;

        check("[] : [String]", "(([] : [Int]) : ?) : [String]");
        check(
          "[] : [String]",
          "let xs : [?] = ([] : [Int]) in xs : [String]",
        );
        incomparable(
          "[] == []",
          "(([] : [Int -> Int]) : ?) == (([] : [?]) : ?)",
        );
        check("false", "let xs = [] in xs == [1]");
        check("[] == []", "(([] : [(?=Int)]) : ?) == (([] : [(a=Int)]) : ?)");
        check("true", "(([] : [Int]) : ?) == (([] : [?]) : ?)");
        incomparable("[] == []", "(([] : [Int]) : ?) == (([] : [Bool]) : ?)");
        incomparable("[] == [1]", "(([] : [Bool]) : ?) == (([1] : [?]) : ?)");
        check(
          "([] : [Bool]) == []",
          "(((([] : [Int]) : ?) : [Bool]) : ?) == (([] : [Int]) : ?)",
        );
        incomparable(
          ~ignore_constructor_types=true,
          "A([]) == A([])",
          "type S=+A(?) in A([] : [Int]) == A([] : [Bool])",
        );
        incomparable(
          ~ignore_constructor_types=true,
          "A(None) == A(None)",
          "type S=+A(?) in A(None@<Int>) == A(None@<Bool>)",
        );
      },
    ),
    one(
      {|let forget = typfun a -> fun (xs : [a]) -> (xs : [?]) in forget@<{ let x : Int; ? }>([{ let x = 1; ? }])|},
    ),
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
    Alcotest.test_case(
      "a sum retains a module's list type over successive casts",
      `Quick,
      () => {
        let prefix = "type S1 = + A({ let xs : [Int] }) in type S2 = + A({ let xs : [?] }) in ";
        let first = "(A({ let xs = [] }) : S1)";
        let one_at_a_time = prefix ++ "let x = " ++ first ++ " in (x : S2)";
        List.iter(
          [
            first,
            "(" ++ first ++ " : S2)",
            "let f = fun (x : Int) -> "
            ++ first
            ++ " in ((f : Int -> S1) : Int -> S2)(0)",
            "case (["
            ++ first
            ++ "] : [S2]) | x :: _ => x | [] => "
            ++ first
            ++ " end",
          ],
          ~f=body => {
            let other = prefix ++ body;
            Alcotest.(check(bool))(
              other,
              true,
              gives_the_same((one_at_a_time, other)),
            );
          },
        );
      },
    ),
    lawful({|let xs = [{let a=1; ?}] in (xs:[{let a:Int}])|}),
    lawful(
      {|type U = + A({ let x : Int }) in let v = A({ let x = 1; ? }) in let w : U = v in w|},
    ),
    one({|let xs : ? = [1, "a"] in xs|}),
    one({|([1, "a"] : ?)|}),
    one({|(([1] : [Int]) @ (["a"] : [String]) : ?)|}),
  ]
  @ List.concat([
      law(
        ~quick=2,
        ~count=30,
        "Empty lists wait for independently fillable labels",
        source(comparable_type),
        independent_labels,
      ),
      law(
        ~quick=3,
        ~count=200,
        "complementary_casts",
        QCheck.triple(element_type, element_type, element_type),
        complementary_casts,
      ),
      law(
        ~quick=4,
        ~count=30,
        "casts move and add fields inside lists and pairs",
        two_programs(nested_fields),
        gives_the_same(~same=Exp.fast_equal),
      ),
      law(
        ~quick=5,
        ~count=100,
        "hiding an element preserves comparability",
        QCheck.pair(
          source(rs => snd(literal(random_ty(rs)))),
          element_type,
        ),
        hidden_element,
      ),
      law(
        ~quick=6,
        ~count=300,
        "empty lists and None agree on equality through holes",
        QCheck.pair(element_type, element_type),
        empty_like_none,
      ),
      law(
        ~quick=4,
        ~count=100,
        "nested comparisons see the same list types",
        QCheck.pair(element_type, element_type),
        nested_comparison,
      ),
      law(
        ~quick=10,
        ~count=2000,
        "random casts in a row",
        source(cast_often),
        short_rows,
      ),
      law(
        ~quick=6,
        ~count=2000,
        "casts in a row are the casts one by one",
        two_programs(in_a_row),
        gives_the_same(~same=Exp.fast_equal),
      ),
      law(
        ~quick=25,
        ~count=1000,
        "casts to recursive types whose argument grows",
        source(growing),
        comes_to_an_end,
      ),
      law(
        ~quick=25,
        ~count=1000,
        "a value that may be lifted, in a constructor",
        two_programs(lifted_in_constructor),
        gives_the_same(~same=same_unrolled),
      ),
      law(
        ~quick=25,
        ~count=1000,
        "a value beside one that may be lifted",
        two_programs(beside_lifted),
        gives_the_same(~same=same_within),
      ),
      law(
        ~quick=40,
        ~count=2000,
        "casts to a type variable",
        two_programs(instantiated),
        gives_the_same(~same=Exp.fast_equal),
      ),
      law(
        ~quick=12,
        ~count=2000,
        "casts of random constructors",
        types_and_value,
        casts_as_each_part,
      ),
      law(
        ~quick=8,
        ~count=500,
        "random constructors, step by step",
        types_and_value,
        ((types, src)) =>
        keeps_law(types ++ src)
      ),
      law(
        ~quick=25,
        ~count=2000,
        "random steps",
        QCheck.make(steps, ~print=((v, (vs, us), ty)) =>
          String.concat(~sep="\n", [v, vs, us, print_ty(ty)])
        ),
        steps_lawfully,
      ),
      law(
        ~quick=15,
        ~count=300,
        "a random list, step by step",
        source(random_list),
        keeps_law,
      ),
      law(
        ~quick=25,
        ~count=2000,
        "a random list",
        source(random_list),
        keeps_type,
      ),
    ]),
);
