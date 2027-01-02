/* The syntax predicates exercises are graded with. */
open Alcotest;
open Test_Statics_Prelude;

type wrapper =
  | Parens
  | Fold
  | Asc;

let wrap = (code: string, wrapper: wrapper): string =>
  switch (wrapper) {
  | Parens => "(" ++ code ++ ")"
  | Fold => "^^fold(" ++ code ++ ")"
  | Asc => "(" ++ code ++ " : Int -> Int)"
  };

let apply_wrappers = (wrappers: list(wrapper), name: string): string =>
  List.fold(wrappers, ~init=name, ~f=wrap);

let gen_wrappers =
  QCheck.Gen.(list_size(int_range(1, 4), oneof_list([Parens, Fold, Asc])));

let check_pred = (law, code, predicate, expected) => {
  let actual = Web.SyntaxTest.predicate_fn(predicate, AtOnce.exp(code));
  if (!Bool.equal(expected, actual)) {
    QCheck.Test.fail_reportf(
      "%s: %s on %s expected %b, got %b",
      law,
      Web.SyntaxTest.show_predicate(predicate),
      code,
      expected,
      actual,
    );
  };
};

/* Wrapping a callee in parentheses, folds or ascriptions preserves its call. */
let wrapped_callee_counts = (wrapped: string) =>
  check_pred(
    "wrapped_callee_counts",
    wrapped ++ "(0)",
    VarApplied("f"),
    true,
  );

/* Wrapping an argument in parentheses, folds or ascriptions never creates a call. */
let wrapped_argument_is_not_a_call = (wrapped: string) =>
  check_pred(
    "wrapped_argument_is_not_a_call",
    "g(" ++ wrapped ++ ")",
    VarApplied("f"),
    false,
  );

let nested_wrappers = QuickAndSlow.aim(~minimum=1, "nested wrappers");
let folded_wrapper = QuickAndSlow.aim(~minimum=1, "folded wrapper");
let parenthesized_wrapper =
  QuickAndSlow.aim(~minimum=1, "parenthesized wrapper");
let ascribed_wrapper = QuickAndSlow.aim(~minimum=1, "ascribed wrapper");

let wrapper_chain_law = wrappers => {
  if (List.length(wrappers) >= 2) {
    QuickAndSlow.reach(nested_wrappers);
  };
  List.iter(
    wrappers,
    ~f=
      fun
      | Fold => QuickAndSlow.reach(folded_wrapper)
      | Parens => QuickAndSlow.reach(parenthesized_wrapper)
      | Asc => QuickAndSlow.reach(ascribed_wrapper),
  );
  let expr = apply_wrappers(wrappers, "f");
  wrapped_callee_counts(expr);
  wrapped_argument_is_not_a_call(expr);
  true;
};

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

let tests = (
  "SyntaxTest",
  [
    test_predicates(
      "A pattern hides the outer function in its branch",
      "case (fun x -> x) | f => f(0) end",
      [(VarApplied("f"), false)],
    ),
    test_predicates(
      "The pattern does not hide a call in the scrutinee",
      "case f(0) | f => f end",
      [(VarApplied("f"), true)],
    ),
    test_predicates(
      "A folded callee still counts",
      "^^fold(f)(0)",
      [(VarApplied("f"), true)],
    ),
    test_predicates(
      "Parentheses preserve a call",
      "(f)(0)",
      [(VarApplied("f"), true)],
    ),
    test_predicates(
      "Type ascription preserves a call",
      "(f : Int -> Int)(0)",
      [(VarApplied("f"), true)],
    ),
    test_predicates(
      "An argument alone is not a call",
      "g((f))",
      [(VarApplied("f"), false)],
    ),
    test_predicates(
      "A call under test is not in tail position",
      "let f(x) = hint \"h\" test f(x) end in f",
      [(IsTailRecursive("f"), false)],
    ),
    test_predicates(
      "A test without f cannot introduce a non-tail call",
      "let f(x) = if x then f(false) else test true end in f",
      [(IsTailRecursive("f"), true)],
    ),
    test_predicates(
      "A polymorphic function with short parameters",
      "let f@<a>(x : a)(n : Int) : a = if n == 0 then x else f@<a>(x)(n - 1) in f@<Int>(1)(2)",
      [
        (IsRecursive("f"), true),
        (IsNotRecursive("f"), false),
        (IsTailRecursive("f"), true),
      ],
    ),
    test_predicates(
      "The same function written with typfun",
      "let f = typfun a -> fun (x:a) -> f@<a>(x) in f",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), true)],
    ),
    test_predicates(
      "A short polymorphic function in a module",
      "{ let f@<a>(x:a):Int = 1 + f@<a>(x) }",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), false)],
    ),
    test_predicates(
      "A module parameter stops at the end of its definition",
      "module M(f : Int -> Int) = { let v = 0 } in f(1)",
      [(VarApplied("f"), true)],
    ),
    test_predicates(
      "A parameter application in the module belongs to the parameter",
      "module M(f : Int -> Int) = { let v = f(1) } in M",
      [(VarApplied("f"), false)],
    ),
    test_predicates(
      "A short parameter can shadow only in its definition",
      "let f=fun x -> module M@<a>(f:Int -> Int)(n:a) : {let v:Int} = {let v = f(1)} in f(x) in f",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), true)],
    ),
    test_predicates(
      "A parameter alone does not make an outer function recursive",
      "let f=fun x -> module M(f:Int -> Int)={let v=f(x)} in x in f",
      [(IsRecursive("f"), false), (IsNotRecursive("f"), true)],
    ),
    test_predicates(
      "An item parameter is local to that item",
      "{ module M@<a>(f:a -> a)(n:a)={let v=f(n)} }",
      [(VarApplied("f"), false)],
    ),
    test_predicates(
      "The next item sees the outer name again",
      "{ module M@<a>(f:a -> a)(n:a)={let v=f(n)};let v=f(1) }",
      [(VarApplied("f"), true)],
    ),
    test_predicates(
      "A function in a short module is collected",
      "module M@<a>(n:a)={let f(x) = f(x)} in M",
      [(IsRecursive("f"), true)],
    ),
    test_predicates(
      "A recursive module function with a type parameter",
      "module f@<a>(x:a) = f@<a>(x) in f",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), true)],
    ),
    test_predicates(
      "A module name hides an outer call in later items",
      "{ module f(x:Int)={let v=x}; let v=f(1) }",
      [(VarApplied("f"), false)],
    ),
    test_predicates(
      "A let parameter has the same scope",
      "let g@<a>(f:a -> a)(x:a) = f(x) in 0",
      [(VarApplied("f"), false)],
    ),
    test_predicates(
      "A parameter can itself shadow the function name",
      "let f@<a>(f:a -> a)(x:a) = f(x) in f",
      [(IsRecursive("f"), false)],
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
  ]
  @ QuickAndSlow.law(
      ~quick=15,
      ~count=100,
      ~aims=[
        nested_wrappers,
        folded_wrapper,
        parenthesized_wrapper,
        ascribed_wrapper,
      ],
      "wrapping a callee preserves a call and wrapping an argument never creates one",
      QCheck.make(~print=ws => apply_wrappers(ws, "f"), gen_wrappers),
      wrapper_chain_law,
    ),
);
