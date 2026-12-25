/* The syntax predicates exercises are graded with. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

let test_predicates = (name, code, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let term = parse_exp(code);
      List.iter(expected, ~f=((predicate, holds)) =>
        check(
          bool,
          Web.SyntaxTest.show_predicate(predicate),
          holds,
          Web.SyntaxTest.predicate_fn(predicate, term),
        )
      );
    },
  );

/* Whether the elaboration makes a fixpoint of every function that a let gives
   to the name, which is how Hazel itself runs a recursive function. */
let elaborates_to_fixpoints = (name, exp: Exp.t): bool => {
  let (_, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  let fixpoints = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Let(p, def, _)
        when Option.equal(String.equal, Pat.get_var(p), Some(name)) =>
      switch (def.term) {
      | FixF(_) => fixpoints := [true, ...fixpoints^]
      | _ when Exp.is_fun(def) => fixpoints := [false, ...fixpoints^]
      /* any other definition is no function */
      | _ => ()
      }
    /* only the lets of the name are looked for */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, elab));
  !List.is_empty(fixpoints^) && List.for_all(fixpoints^, ~f=Fn.id);
};

let qcheck_grader_agrees_with_statics =
  QCheck.Test.make(
    ~name="recursive as in Hazel, with the function sugar and without",
    ~count=300,
    QCheck.make(
      ~print=((sugar, fn)) => sugar ++ "\nwith fun: " ++ fn,
      QCheck.Gen.(
        int_range(1, 3) >>= QCheck_Util.gen_sugar_and_fun(~modules=true)
      ),
    ),
    ((sugar, fn)) => {
      let (sugar, fn) = (AtOnce.exp(sugar), AtOnce.exp(fn));
      let agree = (predicate, expected) =>
        Bool.equal(Web.SyntaxTest.predicate_fn(predicate, sugar), expected)
        || QCheck.Test.fail_reportf(
             "%s should be %b",
             Web.SyntaxTest.show_predicate(predicate),
             expected,
           );
      List.for_all(["f", "g", "x"], ~f=name =>
        agree(IsRecursive(name), elaborates_to_fixpoints(name, fn))
        && List.for_all(
             [
               Web.SyntaxTest.VarApplied(name),
               IsRecursive(name),
               IsNotRecursive(name),
               IsTailRecursive(name),
             ],
             ~f=predicate =>
             agree(predicate, Web.SyntaxTest.predicate_fn(predicate, fn))
           )
      );
    },
  );

let tests = (
  "SyntaxTest",
  [
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      qcheck_grader_agrees_with_statics,
    ),
    test_predicates(
      "A let's functions are found by label when the labels are reordered",
      "let (b=f, a=g) = (a=fun x -> x, b=fun x -> f(x)) in f",
      [
        (IsRecursive("f"), true),
        (IsNotRecursive("f"), false),
        (IsTailRecursive("f"), true),
        (IsRecursive("g"), false),
      ],
    ),
    test_predicates(
      "Another label's function does not make a name recursive",
      "let (b=f, a=g) = (a=fun x -> x, b=fun x -> g(x)) in g",
      [(IsRecursive("g"), false), (IsNotRecursive("g"), true)],
    ),
    test_predicates(
      "An unlabeled function goes to the name whose label is not given",
      "let (b=f, a=g) = (a=fun x -> x, fun x -> f(x)) in f",
      [(IsRecursive("f"), true), (IsRecursive("g"), false)],
    ),
    test_predicates(
      "Unlabeled functions are found in order",
      "let (b=f, a=g) = (fun x -> f(x), fun x -> x) in f",
      [(IsRecursive("f"), true), (IsRecursive("g"), false)],
    ),
    test_predicates(
      "A function without a one-entry pattern's label goes to that entry",
      "let (a=f) = fun x -> f(x) in f",
      [(IsRecursive("f"), true), (IsNotRecursive("f"), false)],
    ),
    test_predicates(
      "A tuple without a one-entry pattern's label goes to that entry",
      "let (a=(f, g)) = (fun x -> f(x), fun x -> x) in f",
      [(IsRecursive("f"), true), (IsRecursive("g"), false)],
    ),
    test_predicates(
      "A one-entry tuple with the pattern's label is matched by its entry",
      "let (a=f) = (a=fun x -> f(x)) in f",
      [(IsRecursive("f"), true)],
    ),
    test_predicates(
      "A one-entry tuple with another label goes whole to the pattern's entry",
      "let (a=f) = (b=fun x -> f(x)) in f",
      [(IsRecursive("f"), false)],
    ),
    test_predicates(
      "A function written with its parameters on the name is recursive",
      "let f(x) = if x < 1 then 0 else f(x - 1) in f(3)",
      [(IsRecursive("f"), true), (IsNotRecursive("f"), false)],
    ),
    test_predicates(
      "A later case arm that binds the name does not hide a recursive call",
      "let f = fun x -> case x | 0 => f(1) | f => 0 end in f(3)",
      [(IsRecursive("f"), true), (IsNotRecursive("f"), false)],
    ),
    test_predicates(
      "A function that only wraps a helper of the same name is not recursive",
      "let f(x) = (let f(y) = if y < 1 then 0 else f(y - 1) in f(x)) in f(3)",
      [(IsRecursive("f"), false), (IsNotRecursive("f"), true)],
    ),
    /* The generator has no functions defined together. */
    test_predicates(
      "A function that only another one of its let calls is applied",
      "let (f, g) = (fun x -> g(x), fun x -> f(x)) in 1",
      [(VarApplied("f"), true), (IsRecursive("f"), false)],
    ),
    /* The property compares tail positions with and without the sugar, but
       does not say which they are. */
    test_predicates(
      "Calls at the end of branches, lets and sequences are tail calls",
      "let f(x, y) = if x < 1 then y else let z = x - 1 in case z | 0 => y | _ => test true end; f(z, y) end in f(3, 0)",
      [(IsTailRecursive("f"), true)],
    ),
    test_predicates(
      "A call in an operand is not a tail call",
      "let f(x) = if x < 1 then 0 else 1 + f(x - 1) in f(3)",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), false)],
    ),
    test_predicates(
      "A call in an argument is not a tail call",
      "let f(x) = if x < 1 then 0 else f(f(x - 1)) in f(3)",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), false)],
    ),
  ],
);
