open Alcotest;
open Language;

let exp = testable(Fmt.using(Exp.show, Fmt.string), Equality.semantic.exp);

open IdTagged.FreshGrammar;

/* The rules at the top of FreeVars.re, checked on generated environments and
   terms over a few names, so binders often shadow: closures and fixpoints
   carrying environments, values with free names, and `x ↦ x` entries. */
module Rules = {
  module Names = FreeVars.Names;
  module StringMap = Stdlib.Map.Make(String);

  let gen_name = QCheck.Gen.oneofl(["a", "b", "x", "y"]);

  let rec gen_term = (depth: int): QCheck.Gen.t(Language.Exp.t) => {
    let leaf =
      QCheck.Gen.oneof([
        QCheck.Gen.map(Exp.var, gen_name),
        QCheck.Gen.return(Exp.int(1)),
        /* A builtin prints as its name, like a variable of that name. */
        QCheck.Gen.map(
          (x): Language.Exp.t => Language.Exp.fresh(BuiltinFun(x)),
          gen_name,
        ),
      ]);
    if (depth <= 0) {
      leaf;
    } else {
      let sub = gen_term(depth - 1);
      QCheck.Gen.frequency([
        (2, leaf),
        (
          2,
          QCheck.Gen.map2(
            (x, body) => Exp.fn(Pat.var(x), body, None, None),
            gen_name,
            sub,
          ),
        ),
        (
          2,
          QCheck.Gen.map3(
            (x, def, body) => Exp.let_(Pat.var(x), def, body),
            gen_name,
            sub,
            sub,
          ),
        ),
        (1, QCheck.Gen.map2((f, a) => Exp.ap(Forward, f, a), sub, sub)),
        (
          1,
          QCheck.Gen.map2(
            (env, body) => Exp.closure(Environment.of_list(env), body),
            gen_env(depth - 1),
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map3(
            (x, body, env) =>
              Exp.fix_f(Pat.var(x), body, Some(Environment.of_list(env))),
            gen_name,
            sub,
            gen_env(depth - 1),
          ),
        ),
      ]);
    };
  }
  and gen_env = (depth: int): QCheck.Gen.t(list((Var.t, Language.Exp.t))) => {
    let entry =
      QCheck.Gen.(
        gen_name
        >>= (
          x =>
            frequency([
              (1, return((x, Exp.var(x)))),
              (3, map(value => (x, value), gen_term(depth))),
            ])
        )
      );
    QCheck.Gen.map(
      entries =>
        List.fold(
          ~f=
            (acc, (x, value)) =>
              List.Assoc.mem(acc, x, ~equal=String.equal)
                ? acc : acc @ [(x, value)],
          ~init=[],
          entries,
        ),
      QCheck.Gen.(list_size(int_bound(3), entry)),
    );
  };

  let rec show_term = (e: Language.Exp.t): string =>
    switch (e.term) {
    | Var(x) => x
    | BuiltinFun(x) => "builtin " ++ x
    | Atom(_) => "1"
    | Fun({term: Var(x), _}, body, _, _) =>
      "(fun " ++ x ++ " -> " ++ show_term(body) ++ ")"
    | Let({term: Var(x), _}, def, body) =>
      "(let "
      ++ x
      ++ " = "
      ++ show_term(def)
      ++ " in "
      ++ show_term(body)
      ++ ")"
    | Ap(_, f, a) => show_term(f) ++ "(" ++ show_term(a) ++ ")"
    | Closure(env, body) => "[" ++ show_env(env) ++ "]" ++ show_term(body)
    | FixF({term: Var(x), _}, body, env) =>
      "(fix "
      ++ x
      ++ " -> "
      ++ show_term(body)
      ++ ")"
      ++ Option.value_map(
           ~default="",
           ~f=env => "[" ++ show_env(env) ++ "]",
           env,
         )
    | _ => Language.Exp.show(e)
    }
  and show_env = env =>
    Environment.to_list(env)
    |> List.map(~f=((x, value)) => x ++ " ↦ " ++ show_term(value))
    |> String.concat(~sep=", ");

  let free_names = (e: Language.Exp.t): Names.t =>
    FreeVars.all(FreeVars.exp(e));

  /* Rule: the result's names are the term's open names less those replaced,
     the names of the values inserted, and the term's sealed names. */
  let expected_names = (env, e: Language.Exp.t): Names.t => {
    let names = FreeVars.exp(e);
    Names.fold(
      (x, acc) =>
        switch (FreeVars.replacement(env, x)) {
        | Some(value) => Names.union(free_names(value), acc)
        | None => Names.add(x, acc)
        },
      names.vars,
      Names.union(names.fixed, names.sealed),
    );
  };

  let has_closure = (e: Language.Exp.t): bool => {
    let found = ref(false);
    let _ =
      Language.Exp.map_term(
        ~f_exp=
          (cont, e) => {
            switch (e.term) {
            | Closure(_)
            | FixF(_, _, Some(_)) => found := true
            | _ => ()
            };
            cont(e);
          },
        e,
      );
    found^;
  };

  /* Rule: a binder is renamed only if its name is sealed beneath it or free in
     a value inserted beneath it. Walks the term and the result together;
     `inserts` maps each name the environment in force replaces to the names
     its value brings in. */
  let needless_renames =
      (env, e: Language.Exp.t, result: Language.Exp.t): list(string) => {
    let found = ref([]);
    let inserts_of = env =>
      Environment.fold(
        ((x, _), acc) =>
          switch (FreeVars.replacement(env, x)) {
          | Some(value) => StringMap.add(x, free_names(value), acc)
          | None => acc
          },
        StringMap.empty,
        env,
      );
    let rec walk = (inserts, e: Language.Exp.t, r: Language.Exp.t) =>
      switch (e.term, r.term) {
      | (Closure(env, body), _) => walk(inserts_of(env), body, r)
      | (FixF(p, body, Some(env)), FixF(p', body', None)) =>
        binder(inserts_of(env), p, body, p', body')
      | (Fun(p, body, _, _), Fun(p', body', _, _))
      | (FixF(p, body, None), FixF(p', body', None)) =>
        binder(inserts, p, body, p', body')
      | (Let(p, def, body), Let(p', def', body')) =>
        walk(inserts, def, def');
        binder(inserts, p, body, p', body');
      | (Ap(_, f, a), Ap(_, f', a')) =>
        walk(inserts, f, f');
        walk(inserts, a, a');
      | _ => ()
      }
    and binder = (inserts, p: Language.Pat.t, body, p': Language.Pat.t, body') =>
      switch (p.term, p'.term) {
      | (Var(x), Var(x')) =>
        let beneath = FreeVars.exp(body);
        let inserted =
          Names.fold(
            (y, acc) =>
              switch (StringMap.find_opt(y, inserts)) {
              | Some(names) when !String.equal(y, x) =>
                Names.union(names, acc)
              | _ => acc
              },
            beneath.vars,
            Names.empty,
          );
        if (!String.equal(x, x')
            && !Names.mem(x, inserted)
            && !Names.mem(x, beneath.sealed)) {
          found := [x ++ " became " ++ x', ...found^];
        };
        let inserts =
          String.equal(x, x')
            ? StringMap.remove(x, inserts)
            : StringMap.add(x, Names.singleton(x'), inserts);
        walk(inserts, body, body');
      | _ => ()
      };
    walk(inserts_of(env), e, result);
    found^;
  };

  let property =
    QCheck.Test.make(
      ~name="Substitution keeps every name and renames only to avoid capture",
      ~count=2000,
      QCheck.make(
        ~print=
          ((env, e)) =>
            show_env(Environment.of_list(env)) ++ " into " ++ show_term(e),
        QCheck.Gen.pair(gen_env(2), gen_term(4)),
      ),
      ((entries, e)) => {
        let env = Environment.of_list(entries);
        let result = Substitution.in_exp(env, e);
        let show_names = names =>
          String.concat(~sep=", ", Names.elements(names));
        if (has_closure(result)) {
          QCheck.Test.fail_reportf("closure left in %s", show_term(result));
        };
        let expected = expected_names(env, e);
        let actual = free_names(result);
        if (!Names.equal(expected, actual)) {
          QCheck.Test.fail_reportf(
            "result %s has free names {%s}, expected {%s}",
            show_term(result),
            show_names(actual),
            show_names(expected),
          );
        };
        switch (needless_renames(env, e, result)) {
        | [] => true
        | renames =>
          QCheck.Test.fail_reportf(
            "result %s renames without need: %s",
            show_term(result),
            String.concat(~sep=", ", renames),
          )
        };
      },
    );
};

/* A second property, whose oracle doesn't go through FreeVars: the scoping
   of the forms it generates is written out by hand below. One name, `a`,
   is replaced by a marker no generated term contains, `q(7)`, and binders
   are named `q` too. In the result no marker sits under a binder of `q`,
   and no `a` is left free. The terms carry no environments (Rules covers
   those); they do have what Rules' don't: holes, patterns with a head or
   a label, and a binder's ascription that quotes an expression. */
module Scoping = {
  let gen_name = QCheck.Gen.oneofl(["a", "q", "x"]);

  let marker = () => Exp.ap(Forward, Exp.var("q"), Exp.int(7));
  let is_marker = (e: Language.Exp.t): bool =>
    switch (e.term) {
    | Ap(_, {term: Var("q"), _}, {term: Atom(Int(n)), _}) =>
      Bigint.equal(n, Bigint.of_int(7))
    | _ => false
    };

  let rec gen_term = (depth: int): QCheck.Gen.t(Language.Exp.t) => {
    let leaf =
      QCheck.Gen.oneof([
        QCheck.Gen.map(Exp.var, gen_name),
        QCheck.Gen.return(Exp.int(1)),
      ]);
    if (depth <= 0) {
      leaf;
    } else {
      let sub = gen_term(depth - 1);
      let pat = gen_pat(depth - 1);
      QCheck.Gen.frequency([
        (2, leaf),
        (
          2,
          QCheck.Gen.map2(
            (p, body) => Exp.fn(p, body, None, None),
            pat,
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map2((p, body) => Exp.fix_f(p, body, None), pat, sub),
        ),
        (2, QCheck.Gen.map3(Exp.let_, pat, sub, sub)),
        (
          1,
          QCheck.Gen.map3(
            (scrut, p, body) => Exp.match(scrut, [(p, body)]),
            sub,
            pat,
            sub,
          ),
        ),
        (1, QCheck.Gen.map2((f, a) => Exp.ap(Forward, f, a), sub, sub)),
        (
          2,
          QCheck.Gen.map2(
            (l, r) => Language.Exp.fresh(MultiHole([Exp(l), Exp(r)])),
            sub,
            sub,
          ),
        ),
      ]);
    };
  }
  and gen_pat = (depth: int): QCheck.Gen.t(Language.Pat.t) => {
    let var = QCheck.Gen.map(Pat.var, gen_name);
    QCheck.Gen.frequency([
      (3, var),
      (
        2,
        QCheck.Gen.map2(
          (p, quoted) => Pat.asc(p, Language.Typ.fresh(ProofOf(quoted))),
          var,
          gen_term(depth),
        ),
      ),
      (1, QCheck.Gen.map2(Pat.ap, var, var)),
      (1, QCheck.Gen.map2(Pat.tup_label, var, var)),
    ]);
  };

  /* The names a pattern binds: not an application's head, nor a label. */
  let rec binders = (p: Language.Pat.t): list(string) =>
    switch (p.term) {
    | Var(x) => [x]
    | Asc(p, _)
    | Ap(_, p)
    | TupLabel(_, p) => binders(p)
    | _ => []
    };

  /* The expressions a pattern's types quote. They are read outside the
     pattern: its own names don't bind them. */
  let rec quoted = (p: Language.Pat.t): list(Language.Exp.t) =>
    switch (p.term) {
    | Asc(p, {term: ProofOf(e), _}) => [e, ...quoted(p)]
    | Asc(p, _)
    | Ap(_, p)
    | TupLabel(_, p) => quoted(p)
    | _ => []
    };

  /* Every expression in `e` with the names bound around it. */
  let rec scoped =
          (bound: list(string), e: Language.Exp.t)
          : list((list(string), Language.Exp.t)) => {
    let under = (p: Language.Pat.t, body) =>
      List.concat_map(quoted(p), ~f=scoped(bound))
      @ scoped(binders(p) @ bound, body);
    let inner =
      switch (e.term) {
      | Fun(p, body, _, _)
      | FixF(p, body, _) => under(p, body)
      | Let(p, def, body) => scoped(bound, def) @ under(p, body)
      | Match(scrut, rules) =>
        scoped(bound, scrut)
        @ List.concat_map(rules, ~f=((p, body)) => under(p, body))
      | Ap(_, f, a) => scoped(bound, f) @ scoped(bound, a)
      | MultiHole(pieces) =>
        List.concat_map(
          pieces,
          ~f=
            fun
            | Exp(piece) => scoped(bound, piece)
            | _ => [],
        )
      | _ => []
      };
    [(bound, e), ...inner];
  };

  let is_bound = (x: string, bound: list(string)): bool =>
    List.mem(bound, x, ~equal=String.equal);

  let is_free = (x: string, (bound, e: Language.Exp.t)): bool =>
    switch (e.term) {
    | Var(y) => String.equal(x, y) && !is_bound(x, bound)
    | _ => false
    };

  /* Whether substituting has a binder to rename: a free `a` under a binder
     of `q`. */
  let must_rename = (e: Language.Exp.t): bool =>
    List.exists(scoped([], e), ~f=((bound, _) as at) =>
      is_free("a", at) && is_bound("q", bound)
    );

  let substituted = (e: Language.Exp.t): Language.Exp.t =>
    Substitution.in_exp(Environment.of_list([("a", marker())]), e);

  let property =
    QCheck.Test.make(
      ~name="Substitution captures no name it inserts and leaves none behind",
      ~count=2000,
      QCheck.make(~print=QCheck_Util.show_core_exp, gen_term(4)),
      e => {
        let result = substituted(e);
        let nodes = scoped([], result);
        if (List.exists(nodes, ~f=is_free("a"))) {
          QCheck.Test.fail_reportf(
            "a free `a` is left in the result: %s",
            QCheck_Util.show_core_exp(result),
          );
        };
        if (List.exists(nodes, ~f=((bound, e)) =>
              is_marker(e) && is_bound("q", bound)
            )) {
          QCheck.Test.fail_reportf(
            "an inserted `q` is bound in the result: %s",
            QCheck_Util.show_core_exp(result),
          );
        };
        true;
      },
    );

  /* The property says something only where a binder has to be renamed.
     Of this fixed sample of what it generates, enough terms have one. */
  let sample = 500;
  let min_renaming = 60;
  let renames_often =
    test_case(
      "Scoping property: enough terms need a rename",
      `Quick,
      () => {
        let terms =
          QCheck.Gen.generate(
            ~n=sample,
            ~rand=Stdlib.Random.State.make([|42|]),
            gen_term(4),
          );
        let renaming = List.count(terms, ~f=must_rename);
        check(
          bool,
          Printf.sprintf(
            "at least %d of %d terms need a rename (got %d)",
            min_renaming,
            sample,
            renaming,
          ),
          true,
          renaming >= min_renaming,
        );
      },
    );
};

/* Substitution reached through evaluation. */
module DuringEvaluation = {
  open Language;

  /* A Fun annotated with a Sig type, which only surface ascriptions desugar
     away, so substitution meets a SigLet pattern inside a type. */
  let sig_annotated_fun_evaluates =
    Test_Evaluator_Prelude.check_evaluates(
      ~name="Sig-annotated Fun substitution", () =>
      IdTagged.FreshGrammar.(
        Exp.fn(
          Pat.var("x"),
          Exp.int(1),
          Some(Language.Typ.fresh(Sig([Sig.sig_let(Pat.var("y"))]))),
          None,
        )
      )
    );

  let tests = [sig_annotated_fun_evaluates];
};

let tests = (
  "Substitution",
  [
    // Basic variable substitution
    test_case(
      "substitute variable with integer",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(42))]);
        let expr = Exp.tuple([Exp.var("x"), Exp.var("x")]);
        let result = Substitution.in_exp(env, expr);
        check(
          exp,
          "x -> 42",
          Exp.tuple([Exp.int(42), Exp.int(42)]),
          result,
        );
      },
    ),
    /* A renamed binder must also avoid the names free in the body it scopes
       over: in `let f = fun z -> x in fun x -> f(x')`, with x and x'
       unbound, `fun x` must not become `fun x'`, capturing the body's x'. */
    test_case(
      "a renamed binder avoids the names free in its body",
      `Quick,
      () => {
        let env =
          Environment.of_list([
            ("f", Exp.fn(Pat.var("z"), Exp.var("x"), None, None)),
          ]);
        let expr =
          Exp.fn(
            Pat.var("x"),
            Exp.ap(Forward, Exp.var("f"), Exp.var("x'")),
            None,
            None,
          );
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun({term: Var(binder), _}, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is neither x nor x'",
            true,
            !String.equal(binder, "x") && !String.equal(binder, "x'"),
          )
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* The new name of a renamed binder must not be captured either, by a
       binder further in or by another binder of the same pattern: with
       f := x, `fun x -> fun x' -> (f, x)` must not become
       `fun x' -> fun x' -> (x, x')`. */
    test_case(
      "a renamed binder's new name is not captured",
      `Quick,
      () => {
        let env = Environment.of_list([("f", Exp.var("x"))]);
        let nested = (outer, inner, first) =>
          Exp.fn(
            Pat.var(outer),
            Exp.fn(
              Pat.var(inner),
              Exp.tuple([first, Exp.var(outer)]),
              None,
              None,
            ),
            None,
            None,
          );
        check(
          exp,
          "f -> x in fun x -> fun x' -> (f, x)",
          nested("y", "z", Exp.var("x")),
          Substitution.in_exp(env, nested("x", "x'", Exp.var("f"))),
        );
        let paired = (left, right, first) =>
          Exp.fn(
            Pat.tuple([Pat.var(left), Pat.var(right)]),
            Exp.tuple([first, Exp.var(left)]),
            None,
            None,
          );
        check(
          exp,
          "f -> x in fun (x, x') -> (f, x)",
          paired("y", "z", Exp.var("x")),
          Substitution.in_exp(env, paired("x", "x'", Exp.var("f"))),
        );
      },
    ),
    /* Stepping `let y = 1 in (fun x -> x + y)(x)` with x unbound: x is free
       in the term but nothing inserted mentions it, so `fun x` keeps its
       name. */
    test_case(
      "a binder that captures nothing inserted keeps its name",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.int(1))]);
        let expr =
          Exp.ap(
            Forward,
            Exp.fn(
              Pat.var("x"),
              Exp.bin_op(Int(Plus), Exp.var("x"), Exp.var("y")),
              None,
              None,
            ),
            Exp.var("x"),
          );
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Ap(_, {term: Fun({term: Var(binder), _}, _, _, _), _}, _) =>
          check(string, "binder", "x", binder)
        | _ =>
          fail("expected an application, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A closure brings in the names its environment's values mention:
       substituting f := (fun a -> b with b = n) into `fun n -> f` must
       rename the `n`. */
    test_case(
      "a name a nested closure brings in is avoided",
      `Quick,
      () => {
        let closure =
          Exp.closure(
            Environment.of_list([("b", Exp.var("n"))]),
            Exp.fn(Pat.var("a"), Exp.var("b"), None, None),
          );
        let env = Environment.of_list([("f", closure)]);
        let expr = Exp.fn(Pat.var("n"), Exp.var("f"), None, None);
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun({term: Var(binder), _}, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is not n",
            true,
            !String.equal(binder, "n"),
          )
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* Likewise a fixpoint the evaluator closed over its environment:
       substituting f := (fix g -> fun a -> b with b = n) into `fun n -> f`
       must rename the `n`. */
    test_case(
      "a name a nested fixpoint brings in is avoided",
      `Quick,
      () => {
        let fixpoint =
          Exp.fix_f(
            Pat.var("g"),
            Exp.fn(Pat.var("a"), Exp.var("b"), None, None),
            Some(Environment.of_list([("b", Exp.var("n"))])),
          );
        let env = Environment.of_list([("f", fixpoint)]);
        let expr = Exp.fn(Pat.var("n"), Exp.var("f"), None, None);
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun({term: Var(binder), _}, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is not n",
            true,
            !String.equal(binder, "n"),
          )
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A closure seals the names it mentions: substituting b' := 2 into
       `(fun b -> (v with v = b' + 0)) with b = 1` replaces nothing inside,
       and `fun b` must not become `fun b'`, capturing the b' the inner
       closure brings in. */
    test_case(
      "a name a nested closure brings in stays free",
      `Quick,
      () => {
        let env = Environment.of_list([("b'", Exp.int(2))]);
        let inner =
          Exp.closure(
            Environment.of_list([
              ("v", Exp.bin_op(Int(Plus), Exp.var("b'"), Exp.int(0))),
            ]),
            Exp.var("v"),
          );
        let expr =
          Exp.closure(
            Environment.of_list([("b", Exp.int(1))]),
            Exp.fn(Pat.var("b"), inner, None, None),
          );
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun({term: Var(binder), _}, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is not b'",
            true,
            !String.equal(binder, "b'"),
          );
          check(
            bool,
            "b' is free in " ++ Language.Exp.show(result),
            true,
            FreeVars.Names.mem("b'", FreeVars.all(FreeVars.exp(result))),
          );
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    // Capture avoidance
    test_case(
      "capture avoidance",
      `Quick,
      () => {
        let env =
          Environment.of_list([("x", Exp.var("x")), ("y", Exp.var("x"))]);
        let expr = Exp.fn(Pat.var("x"), Exp.var("y"), None, None);
        let result = Substitution.in_exp(env, expr);
        let expected = Exp.fn(Pat.var("x'"), Exp.var("x"), None, None);
        check(exp, "x -> x in fn x. x", expected, result);
      },
    ),
    // Shadowing
    test_case(
      "shadowing",
      `Quick,
      () => {
        let env =
          Environment.of_list([("x", Exp.int(1)), ("y", Exp.int(2))]);
        let expr =
          Exp.let_(
            Pat.var("x"),
            Exp.int(3),
            Exp.tuple([Exp.var("x"), Exp.var("y")]),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var("x"),
            Exp.int(3),
            Exp.tuple([Exp.var("x"), Exp.int(2)]),
          );
        check(exp, "x -> 1, y -> 2 in let x = 3 in (x, y)", expected, result);
      },
    ),
    /* A shadowing binder must not rewrite free refs on the RHS. An entry
       `y ↦ y` replaces nothing, so nothing is renamed either (the terms
       are compared up to bound names). */
    test_case(
      "shadowing let RHS keeps outer var",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.var("y"))]);
        let expr = Exp.let_(Pat.var("y"), Exp.var("y"), Exp.var("y"));
        let result = Substitution.in_exp(env, expr);
        check(exp, "let y = y in y stays as it is", expr, result);
        check(
          bool,
          "the definition's y is still free",
          true,
          FreeVars.Names.mem("y", FreeVars.all(FreeVars.exp(result))),
        );
      },
    ),
    /* A `Sig` type carries patterns, so substituting through a function's
       annotation must reach under it. Statics desugars `Sig` away, so build
       it directly. */
    test_case(
      "substitute through a Sig-annotated function",
      `Quick,
      () => {
        let sig_ty = Language.Typ.fresh(Sig([Sig.sig_let(Pat.var("y"))]));
        let env = Environment.of_list([("x", Exp.int(1))]);
        let expr = Exp.fn(Pat.var("p"), Exp.var("x"), Some(sig_ty), None);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.fn(Pat.var("p"), Exp.int(1), Some(sig_ty), None);
        check(
          exp,
          "substitution reaches under a Sig annotation",
          expected,
          result,
        );
      },
    ),
    /* An expression in a binder's ascription is outside that binder, and a
       value put there has its names: `k ↦ n + 1` under `fun n ->` renames
       that `n`, also when `k` occurs only in an inner binder's type. */
    test_case(
      "a value put in a binder's ascription is not captured",
      `Quick,
      () => {
        let proposition = (n, k) =>
          Language.Typ.fresh(ProofOf(Exp.bin_op(Int(GreaterThan), n, k)));
        let term = (outer, ty) =>
          Exp.fn(
            Pat.var(outer),
            Exp.fn(Pat.asc(Pat.var("h"), ty), Exp.var("h"), None, None),
            None,
            None,
          );
        let value = Exp.bin_op(Int(Plus), Exp.var("n"), Exp.int(1));
        let result =
          Substitution.in_exp(
            Environment.of_list([("k", value)]),
            term("n", proposition(Exp.var("n"), Exp.var("k"))),
          );
        check(
          exp,
          "k -> n + 1 in fun n -> fun (h : proof_of n > k end) -> h",
          term("n'", proposition(Exp.var("n'"), value)),
          result,
        );
        check(
          bool,
          "the value's n is free in the result",
          true,
          FreeVars.Names.mem("n", FreeVars.all(FreeVars.exp(result))),
        );
        /* in a function's argument type too */
        let typed = (outer, ty) =>
          Exp.fn(
            Pat.var(outer),
            Exp.fn(Pat.var("h"), Exp.var("h"), Some(ty), None),
            None,
            None,
          );
        check(
          exp,
          "k -> n + 1 in a function's argument type",
          typed("n'", proposition(Exp.var("n'"), value)),
          Substitution.in_exp(
            Environment.of_list([("k", value)]),
            typed("n", proposition(Exp.var("n"), Exp.var("k"))),
          ),
        );
      },
    ),
    /* A hole's pieces are substituted into, so a name put there is as
       free as one put anywhere else. */
    test_case(
      "a value put in a hole is not captured",
      `Quick,
      () => {
        let hole = (l, r) =>
          Language.Exp.fresh(MultiHole([Exp(l), Exp(r)]));
        let term = (param, piece) =>
          Exp.fn(Pat.var(param), hole(piece, Exp.int(1)), None, None);
        let result =
          Substitution.in_exp(
            Environment.of_list([("x", Exp.var("y"))]),
            term("y", Exp.var("x")),
          );
        check(
          exp,
          "x -> y in fun y -> x !!! 1",
          term("y'", Exp.var("y")),
          result,
        );
        check(
          bool,
          "the value's y is free in the result",
          true,
          FreeVars.Names.mem("y", FreeVars.all(FreeVars.exp(result))),
        );
      },
    ),
    /* The head of an application pattern and the label of a field are no
       binders, so a use of that name in the body is still the outer one. */
    test_case(
      "a pattern's head and label bind nothing",
      `Quick,
      () => {
        let rule = (p, body) => Exp.match(Exp.var("e"), [(p, body)]);
        let env = Environment.of_list([("f", Exp.int(1))]);
        let head = Pat.ap(Pat.var("f"), Pat.var("x"));
        check(
          exp,
          "f -> 1 in case e | f(x) => f end",
          rule(head, Exp.int(1)),
          Substitution.in_exp(env, rule(head, Exp.var("f"))),
        );
        let field = Pat.tup_label(Pat.var("f"), Pat.var("x"));
        check(
          exp,
          "f -> 1 in case e | (f=x) => f end",
          rule(field, Exp.int(1)),
          Substitution.in_exp(env, rule(field, Exp.var("f"))),
        );
      },
    ),
    // Fixpoints
    test_case(
      "substitute in fixpoint",
      `Quick,
      () => {
        let env =
          Environment.of_list([("f", Exp.var("g")), ("g", Exp.var("h"))]);
        let expr = Exp.fix_f(Pat.var("f"), Exp.var("f"), None);
        let result = Substitution.in_exp(env, expr);
        let expected = Exp.fix_f(Pat.var("f"), Exp.var("f"), None);
        check(exp, "f -> g, g -> h in fix f. f", expected, result);
      },
    ),
    /* A let's binder scopes over its body, not its definition: in
       `let x = (x, 2) in x` the definition's x is the OUTER x. The binder
       is renamed away from capture (x is in env), and the definition once
       got that renaming too, `let x' = (x', 2) in x'`, which left it
       unbound. */
    test_case(
      "a let's definition sees the outer binding",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(1))]);
        let expr =
          Exp.let_(
            Pat.var("x"),
            Exp.tuple([Exp.var("x"), Exp.int(2)]),
            Exp.var("x"),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var("x"),
            Exp.tuple([Exp.int(1), Exp.int(2)]),
            Exp.var("x"),
          );
        check(exp, "x -> 1 in let x = (x, 2) in x", expected, result);
      },
    ),
    /* Substituting a constructor under a module binding of the same name:
       read back by name, `let A = 1 in A` would make `A` the binding. The
       binder is renamed, with a digit (a capitalized name can't take a
       prime). Checked by name: `exp` compares up to renaming. */
    test_case(
      "y -> A in let A = 1 in y renames the binder to A2",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.constructor("A", None))]);
        let expr = Exp.let_(Pat.var("A"), Exp.int(1), Exp.var("y"));
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Let({term: Var(binder), _}, _, {term: Constructor(c, _), _}) =>
          check(string, "renamed binder", "A2", binder);
          check(string, "the constructor is unchanged", "A", c);
        | _ =>
          fail("expected let A2 = 1 in A, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A builtin prints as its bare name, so inserting one under a binder
       of that name renames the binder: `fun abs -> abs(abs)` would read
       as the parameter applied to itself. */
    test_case(
      "f -> abs in fun abs -> f(abs) renames the binder",
      `Quick,
      () => {
        let env =
          Environment.of_list([
            ("f", Language.Exp.fresh(BuiltinFun("abs"))),
          ]);
        let expr =
          Exp.fn(
            Pat.var("abs"),
            Exp.ap(Forward, Exp.var("f"), Exp.var("abs")),
            None,
            None,
          );
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun(
            {term: Var(binder), _},
            {
              term: Ap(_, {term: BuiltinFun(f), _}, {term: Var(arg), _}),
              _,
            },
            _,
            _,
          ) =>
          check(string, "the builtin is unchanged", "abs", f);
          check(
            bool,
            "the binder is renamed",
            false,
            String.equal(binder, "abs"),
          );
          check(string, "the argument follows the binder", binder, arg);
        | _ =>
          fail(
            "expected fun abs' -> abs(abs'), got "
            ++ Language.Exp.show(result),
          )
        };
      },
    ),
    test_case(
      "Renamed names stay names of the same kind",
      `Quick,
      () => {
        check(string, "x", "x'", Var.next_name("x"));
        check(string, "A", "A2", Var.next_name("A"));
        check(string, "A2", "A3", Var.next_name("A2"));
        check(string, "A9", "A10", Var.next_name("A9"));
        check(string, "B12x", "B12x2", Var.next_name("B12x"));
        /* A suffix at the largest int, or too long to read as one, gets
           a `2` appended rather than wrapping around. */
        let max = Int.to_string(Int.max_value);
        check(
          string,
          "A<max>",
          "A" ++ max ++ "2",
          Var.next_name("A" ++ max),
        );
        check(
          string,
          "A<long>",
          "A" ++ max ++ "02",
          Var.next_name("A" ++ max ++ "0"),
        );
        /* Any uppercase or titlecase letter starts a constructor name. */
        check(string, "Ä", "Ä2", Var.next_name("Ä"));
        check(string, "ǅ", "ǅ2", Var.next_name("ǅ"));
        check(
          bool,
          "Ä2 is a constructor name",
          true,
          Token.is_ctr(Var.next_name("Ä")),
        );
      },
    ),
    QCheck_alcotest.to_alcotest(Rules.property),
    QCheck_alcotest.to_alcotest(Scoping.property),
    Scoping.renames_often,
  ]
  @ DuringEvaluation.tests,
);
