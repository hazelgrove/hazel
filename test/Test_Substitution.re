open Alcotest;
open Language;

let exp = testable(Fmt.using(Exp.show, Fmt.string), Equality.semantic.exp);

/* Binder names, list element types and what is in a type's hole compared
   exactly, everything else as in `exp`. */
let named =
  testable(
    Fmt.using(Test_Menhir.print_exp, Fmt.string),
    Equality.equality({
      ...Equality.semantic_settings,
      exp_alpha: false,
      ignore_list_types: false,
      ignore_unknown_provenance: false,
    }).
      exp,
  );

open IdTagged.FreshGrammar;

let named_case = (name, bindings, into, expected) => {
  let parse = Test_Evaluator_Prelude.parse_exp;
  test_case(
    name,
    `Quick,
    () => {
      let env =
        Environment.of_bindings(
          List.map(~f=((x, v)) => (x, parse(v)), bindings),
        );
      check(
        named,
        into,
        parse(expected),
        Substitution.in_exp(env, parse(into)),
      );
    },
  );
};

let tests = (
  "Substitution",
  [
    named_case(
      "renaming a module changes its type paths and leaves the type namespace alone",
      [("y", "m")],
      "module m={type T=Bool} in type m=(T=Int) in ((true:m.T),(1:m..T),y)",
      "module m'={type T=Bool} in type m=(T=Int) in ((true:m'.T),(1:m..T),m)",
    ),
    named_case(
      "a path free in an inserted term cannot be captured",
      [("y", "(1:m.T)")],
      "fun m -> ((true:m.T), y)",
      "fun m' -> ((true:m'.T), (1:m.T))",
    ),
    named_case(
      "freshening avoids a name used only as a path root",
      [("y", "m")],
      "fun m -> ((true:m'.T), y)",
      "fun m'' -> ((true:m'.T), m)",
    ),
    named_case(
      "a signature member shields the path after it",
      [("m", "n")],
      "let v : {let x:m.T;module m:{type T=Bool};let y:m.T} = ? in v.y",
      "let v : {let x:n.T;module m:{type T=Bool};let y:m.T} = ? in v.y",
    ),
    named_case(
      "a module binder avoids capturing an inserted name",
      [("y", "a")],
      "module a = { let x = 1 } in a.x + y",
      "module a' = { let x = 1 } in a'.x + a",
    ),
    test_case(
      "a module binding scopes only over the body",
      `Quick,
      () => {
        let free = s => Language.Exp.free_vars(AtOnce.exp(s));
        check(
          list(string),
          "local",
          [],
          free("module a = { let x = 1 } in a.x"),
        );
        check(
          list(string),
          "definition",
          ["a"],
          free("module a = { let x = a } in a.x"),
        );
      },
    ),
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
    named_case(
      "a name quoted in a derivation term is not captured",
      [("$x", "of_alfa_exp $y end")],
      "fun $y -> of_alfa_exp $x + $y end",
      "fun $y' -> of_alfa_exp $y + $y' end",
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
    /* A binder that would capture is renamed, and the member keeps its
       label. */
    test_case(
      "a module member's binder is renamed, its label is not",
      `Quick,
      () => {
        let env =
          Environment.of_list([("x", Exp.var("x")), ("y", Exp.var("x"))]);
        let expr =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("z"), Exp.var("y")),
          ]);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.module_([
            Language.Mod.fresh(
              ModRenamed([("x'", "x")], Pat.var("x'"), Exp.int(1)),
            ),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        check(exp, "the outer x is not captured", expected, result);
        check(
          list(string),
          "the member is still x",
          ["x", "z"],
          switch (result.term) {
          | Module(items) => List.concat_map(~f=Language.Mod.labels, items)
          /* Substitution keeps the form. */
          | _ => []
          },
        );
      },
    ),
    /* Renaming one binder of a pattern must not take a name another binder in
       the same pattern already uses. */
    test_case(
      "a renamed module binder avoids sibling binders in the same pattern",
      `Quick,
      () => {
        let env = Environment.of_list([("z", Exp.var("x"))]);
        let expr =
          Exp.module_([
            Mod.mod_let(
              Pat.tuple([Pat.var("x"), Pat.var("x'")]),
              Exp.tuple([Exp.int(1), Exp.int(2)]),
            ),
            Mod.mod_let(
              Pat.var("y"),
              Exp.tuple([Exp.var("x"), Exp.var("x'"), Exp.var("z")]),
            ),
          ]);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.module_([
            Language.Mod.fresh(
              ModRenamed(
                [("x''", "x")],
                Pat.tuple([Pat.var("x''"), Pat.var("x'")]),
                Exp.tuple([Exp.int(1), Exp.int(2)]),
              ),
            ),
            Mod.mod_let(
              Pat.var("y"),
              Exp.tuple([Exp.var("x''"), Exp.var("x'"), Exp.var("x")]),
            ),
          ]);
        check(named, "x and x' stay distinct", expected, result);
      },
    ),
    /* And a later item sees the member, not the substitution. */
    test_case(
      "a later item sees the member it follows",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(9))]);
        let expr =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        check(exp, "x is the member, not 9", expected, result);
      },
    ),
    /* An evaluated binding is not a binder: the step that made it already
       substituted its value into the items that follow, so shadowing here
       would swallow that substitution and leave them stuck. */
    test_case(
      "an evaluated binding does not shadow the items that follow",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(9))]);
        let expr =
          Exp.module_([
            Language.Mod.fresh(ModVal("x", Exp.int(9))),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        let expected =
          Exp.module_([
            Language.Mod.fresh(ModVal("x", Exp.int(9))),
            Mod.mod_let(Pat.var("z"), Exp.int(9)),
          ]);
        let result = Substitution.in_exp(env, expr);
        check(exp, "z sees the value x was bound to", expected, result);
      },
    ),
    /* A type item's definition can mention values inside proof_of. */
    test_case(
      "a module type item's definition is substituted",
      `Quick,
      () => {
        let env = Environment.of_list([("n", Exp.int(1))]);
        let mod_with = e =>
          Exp.module_([
            Mod.mod_type(TPat.var("P"), Typ.proof_of(e)),
            Mod.mod_let(Pat.var("x"), e),
          ]);
        let result = Substitution.in_exp(env, mod_with(Exp.var("n")));
        check(
          exp,
          "n -> 1 inside ModType proof_of",
          mod_with(Exp.int(1)),
          result,
        );
      },
    ),
    /* A signature's item types are types like any other: an expression a
       member's type mentions is substituted. */
    test_case(
      "a signature member's type is substituted",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(42))]);
        let ascribed = e =>
          Exp.asc(
            Exp.int(1),
            Typ.sig_([
              Sig.sig_let(Pat.asc(Pat.var("p"), Typ.proof_of(e))),
            ]),
          );
        let result = Substitution.in_exp(env, ascribed(Exp.var("x")));
        check(
          exp,
          "x -> 42 in 1 : { let p : proof_of x end }",
          ascribed(Exp.int(42)),
          result,
        );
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
    named_case(
      "an argument's free variable is not captured",
      [("x", "y")],
      "fun y -> x",
      "fun y' -> y",
    ),
    named_case(
      "a closed argument renames nothing",
      [("l", "[1, 2]")],
      "case l | [] => 0 | x :: xs => x + sum(xs) end",
      "case [1, 2] | [] => 0 | x :: xs => x + sum(xs) end",
    ),
    named_case(
      "a renamed binder avoids the body's own free variables",
      [("y", "x")],
      "fun x -> (x, x', y)",
      "fun x'' -> (x'', x', x)",
    ),
    named_case(
      "a binder under a renamed one doesn't take the renamed one's new name",
      [("a", "y"), ("b", "y'")],
      "fun y -> fun y' -> (a, b, y)",
      "fun y'' -> fun y''' -> (y, y', y'')",
    ),
    /* A renamed binder avoids the expression's free names whatever made
       it rename: an inserted name the environment already lists, a
       binding it shadows, or an enclosing binder of the same name. */
    named_case(
      "a binder renamed for an already-listed name avoids free names",
      [("a", "x"), ("x", "1")],
      "fun x -> (x, x', a)",
      "fun x'' -> (x'', x', x)",
    ),
    named_case(
      "a binder shadowing a binding avoids free names",
      [("x", "1")],
      "fun x -> (x, x')",
      "fun x'' -> (x'', x')",
    ),
    named_case(
      "a binder shadowing an enclosing binder avoids free names",
      [],
      "fun x -> fun x -> x'",
      "fun x -> fun x'' -> x'",
    ),
    named_case(
      "a free name of the expression renames no binder",
      [("y", "x")],
      "(z, fun z -> (z, y))",
      "(z, fun z -> (z, x))",
    ),
    named_case(
      "every capturing binder of a pattern is renamed",
      [("z", "(x, y)")],
      "fun (x, y, w) -> (z, w)",
      "fun (x', y', w) -> ((x, y), w)",
    ),
    /* Through nested tuple and list patterns, a later binder avoids both
       the names earlier binders were renamed to and the body's free names. */
    named_case(
      "a nested pattern's binders avoid earlier renamings and free names",
      [("z", "x")],
      "fun (x, [x', y]) -> (x, x', y, x'', z)",
      "fun (x', [x''', y]) -> (x', x''', y, x'', x)",
    ),
    named_case(
      "a let's definition is outside its binder",
      [("y", "x")],
      "let x = y in (x, y)",
      "let x' = x in (x', x)",
    ),
    named_case(
      "function sugar's parameter is bound in the definition, not the body",
      [("x", "1")],
      "let g(x) = (x, g) in (x, g)",
      "let g = fun x' -> (x', g) in (1, g)",
    ),
    named_case(
      "a forall's binder is renamed like a function's",
      [("y", "x")],
      "forall x -> (x, y)",
      "forall x' -> (x', x)",
    ),
    named_case(
      "a case's scrutinee is outside its binders",
      [("y", "x")],
      "case y | x => (x, y) end",
      "case x | x' => (x', x) end",
    ),
    /* A theorem's name scopes over its body, not its statement. */
    test_case(
      "a theorem's binder is renamed, its statement is outside it",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.var("x"))]);
        let expr =
          Exp.theorem(
            Pat.var("x"),
            Exp.var("y"),
            Exp.tuple([Exp.var("x"), Exp.var("y")]),
          );
        let expected =
          Exp.theorem(
            Pat.var("x'"),
            Exp.var("x"),
            Exp.tuple([Exp.var("x'"), Exp.var("x")]),
          );
        check(
          named,
          "y -> x in theorem x = y in (x, y)",
          expected,
          Substitution.in_exp(env, expr),
        );
      },
    ),
    /* A FixF's own environment is substituted in, and its binder is
       renamed away from a name free in a value from that environment. */
    test_case(
      "a fixpoint's binder avoids a name from its own environment",
      `Quick,
      () => {
        let fix_env = Environment.of_list([("a", Exp.var("f"))]);
        let expr =
          Exp.fix_f(
            Pat.var("f"),
            Exp.tuple([Exp.var("f"), Exp.var("a")]),
            Some(fix_env),
          );
        let expected =
          Exp.fix_f(
            Pat.var("f'"),
            Exp.tuple([Exp.var("f'"), Exp.var("f")]),
            None,
          );
        check(
          named,
          "fix f [a -> f]. (f, a)",
          expected,
          Substitution.in_exp(Environment.empty, expr),
        );
      },
    ),
    /* f0 = fun _ -> 0, and f(k+1) = fun _ -> fk as a closure over the
       environment that binds fk. Each inserted value is normalised once,
       so this takes time polynomial in the chain's length. Normalising
       each value twice, once to list its free names and again to insert
       it, took time exponential in the length (a regression hangs this
       test rather than failing it). */
    test_case(
      "a chain of closures is normalised without blowing up",
      `Quick,
      () => {
        let depth = 40;
        let name = k => "f" ++ Int.to_string(k);
        let fun_ = body => Exp.fn(Pat.wild(), body, None, None);
        let rec chain = k =>
          k == 0
            ? Environment.of_list([(name(0), fun_(Exp.int(0)))])
            : {
              let env = chain(k - 1);
              Environment.extend(
                env,
                (name(k), Exp.closure(env, fun_(Exp.var(name(k - 1))))),
              );
            };
        let rec expected = k =>
          k == 0 ? fun_(Exp.int(0)) : fun_(expected(k - 1));
        check(
          named,
          "f" ++ Int.to_string(depth),
          expected(depth),
          Substitution.in_exp(chain(depth), Exp.var(name(depth))),
        );
      },
    ),
    /* As above, but f1 = fun f0 -> f0 and f(k+2) = fun (f(k+1), fk) ->
       (f(k+1), fk): each body shadows the names its environment binds, so
       no value from the environment is inserted. Normalising the values of
       shadowed names anyway took time exponential in the chain's length. */
    test_case(
      "values of names a binder shadows are not normalised",
      `Quick,
      () => {
        let depth = 40;
        let name = k => "f" ++ Int.to_string(k);
        let names = k => k == 1 ? [name(0)] : [name(k - 1), name(k - 2)];
        let pat = (~prime, k) => {
          let p = x => Pat.var(prime ? x ++ "'" : x);
          k == 1 ? p(name(0)) : Pat.tuple(List.map(~f=p, names(k)));
        };
        let body = (~prime, k) => {
          let v = x => Exp.var(prime ? x ++ "'" : x);
          k == 1 ? v(name(0)) : Exp.tuple(List.map(~f=v, names(k)));
        };
        let fun_ = (~prime, k) =>
          Exp.fn(pat(~prime, k), body(~prime, k), None, None);
        let rec chain = k =>
          k == 0
            ? Environment.of_list([
                (name(0), Exp.fn(Pat.wild(), Exp.int(0), None, None)),
              ])
            : {
              let env = chain(k - 1);
              Environment.extend(
                env,
                (name(k), Exp.closure(env, fun_(~prime=false, k))),
              );
            };
        check(
          named,
          "f" ++ Int.to_string(depth),
          fun_(~prime=true, depth),
          Substitution.in_exp(chain(depth), Exp.var(name(depth))),
        );
      },
    ),
    /* An element type can be far larger than its list. */
    test_case(
      "a list's element type is not rebuilt",
      `Quick,
      () => {
        let ty = Typ.prod([Typ.int(), Typ.string()]);
        let list = Exp.list_lit(~ty, [Exp.var("x")]);
        let env = Environment.of_list([("x", Exp.int(1))]);
        check(
          bool,
          "one object",
          true,
          switch (Substitution.in_exp(env, list).term) {
          | ListLit(([_], ty')) => phys_equal(ty, ty')
          /* Intentionally a wildcard: it must give back the list, so any
             other form fails. */
          | _ => false
          },
        );
      },
    ),
    test_case(
      "an element type that holds an expression is substituted in",
      `Quick,
      () => {
        let list = x =>
          Exp.list_lit(~ty=Typ.list(Typ.proof_of(x)), [Exp.var("y")]);
        let env =
          Environment.of_list([("x", Exp.int(1)), ("y", Exp.int(2))]);
        check(
          testable(
            Fmt.using(Language.Exp.show, Fmt.string),
            Language.Exp.fast_equal,
          ),
          "[y] : [[proof_of x]]",
          Exp.list_lit(
            ~ty=Typ.list(Typ.proof_of(Exp.int(1))),
            [Exp.int(2)],
          ),
          Substitution.in_exp(env, list(Exp.var("x"))),
        );
        /* A value put under the binder must not have its y captured. */
        let env = Environment.of_list([("x", Exp.var("y"))]);
        let under = (y, x) =>
          Exp.fn(
            Pat.var(y),
            Exp.list_lit(~ty=Typ.proof_of(x), []),
            None,
            None,
          );
        check(
          named,
          "fun y -> [] : [proof_of x]",
          under("y'", Exp.var("y")),
          Substitution.in_exp(env, under("y", Exp.var("x"))),
        );
      },
    ),
    /* Patterns embedded inside a type (a signature item in an unnormalized
       Sig or a pattern in a malformed type's MultiHole) must not crash
       substitution, and expressions inside them are still substituted
       without renaming signature member names (#3264). */
    test_case(
      "substitution into a type containing a pattern or signature item",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(1))]);
        let sig_typ = value =>
          Language.Typ.fresh(
            Sig(
              Open([
                Language.Sig.fresh(
                  SigLet(Pat.asc(Pat.var("x"), Typ.proof_of(value))),
                ),
              ]),
            ),
          );
        let fn_with = ty =>
          Exp.fn(Pat.asc(Pat.var("m"), ty), Exp.var("m"), None, None);
        check(
          named,
          "SigLet inside a type substitutes its expression and keeps its member name",
          fn_with(sig_typ(Exp.int(1))),
          Substitution.in_exp(env, fn_with(sig_typ(Exp.var("x")))),
        );
        let hole_typ = value =>
          Typ.unknown(
            Hole(
              MultiHole([
                Language.Grammar.Pat(
                  Pat.asc(Pat.var("p"), Typ.proof_of(value)),
                ),
              ]),
            ),
          );
        check(
          named,
          "MultiHole holding a pattern in a type substitutes its expression",
          fn_with(hole_typ(Exp.int(1))),
          Substitution.in_exp(env, fn_with(hole_typ(Exp.var("x")))),
        );
        List.iter(
          [
            "fun (m : [{ let x : Int } 1]) -> m",
            "fun (m : ({ let x : Int } 1)) -> m",
            "fun (m : + A({ let x : Int } 1)) -> m",
          ],
          ~f=src =>
          ignore(Test_Evaluator_Prelude.parse_and_evaluate(src))
        );
        check(
          named,
          "evaluation substitutes into the pattern",
          Test_Evaluator_Prelude.parse_and_evaluate(
            "fun (m : + A({ let x : proof_of(1) } 1)) -> (m, 1)",
          ),
          Test_Evaluator_Prelude.parse_and_evaluate(
            "let a = 1 in fun (m : + A({ let x : proof_of(a) } 1)) -> (m, a)",
          ),
        );
      },
    ),
  ],
);
