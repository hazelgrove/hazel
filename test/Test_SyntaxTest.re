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

/* Whether some let of the name becomes a fixpoint in the elaboration, which is
   how Hazel itself runs a recursive function, and the name's own function in it
   uses the name: a let of two functions is also one if either uses the other. */
let elaborates_to_fixpoint = (name, exp: Exp.t): bool => {
  let (_, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  let uses_itself = (p, def) =>
    Option.equal(String.equal, Pat.is_var(p), Some(name))
    && List.mem(Exp.free_vars(def), name, ~equal=String.equal);
  let found = ref(false);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | FixF(p, def, _) =>
      let recursive =
        switch (Pat.unannotated(p).term, Exp.strip_value_wrappers(def).term) {
        | (Tuple(ps), Tuple(defs)) =>
          List.exists2_exn(ps, defs, ~f=(p, def) =>
            uses_itself(TupleEntry.value(p), TupleEntry.value(def))
          )
        /* any other let defines one name */
        | _ => uses_itself(p, def)
        };
      found := found^ || recursive;
    /* Both a let and a module item may elaborate to a fixpoint. */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, elab));
  found^;
};

let names = ["f", "g", "x"];

let agrees = (property, sugar, predicate, expected) =>
  Bool.equal(Web.SyntaxTest.predicate_fn(predicate, sugar), expected)
  || QCheck.Test.fail_reportf(
       "%s: %s should be %b",
       property,
       Web.SyntaxTest.show_predicate(predicate),
       expected,
     );

/* A recursive name has a fixpoint whose corresponding function mentions it. */
let recursion_matches_fixpoints = (sugar, fn) =>
  List.for_all(names, ~f=name =>
    agrees(
      "recursion_matches_fixpoints",
      sugar,
      IsRecursive(name),
      elaborates_to_fixpoint(name, fn),
    )
  );

let same_grades = (property, names, left, right) =>
  List.for_all(names, ~f=name =>
    List.for_all(
      [
        Web.SyntaxTest.VarApplied(name),
        IsRecursive(name),
        IsNotRecursive(name),
        IsTailRecursive(name),
      ],
      ~f=predicate =>
      agrees(
        property,
        left,
        predicate,
        Web.SyntaxTest.predicate_fn(predicate, right),
      )
    )
  );

/* Referring to f in the type of one arm must leave the other arm's
   calls and their tail positions alone. */
let type_path_preserves_grades = body => {
  let program = ty =>
    Printf.sprintf(
      "module G(y:Int -> Int) = {type T = Int} in let f(z:Int) : Int = if z == 0 then (z : %s) else (%s) in f",
      ty,
      body,
    )
    |> AtOnce.exp;
  same_grades(
    "type_path_preserves_grades",
    ["f"],
    program("G(f).T"),
    program("Int"),
  );
};

/* Selecting the same function from a tuple preserves its recursion grades. */
let selection_preserves_recursion = body => {
  let f = "fun z -> (" ++ body ++ ")";
  let direct = AtOnce.exp("let f = " ++ f ++ " in f");
  let selected =
    AtOnce.exp("let f = (a=" ++ f ++ ", b=fun z -> 1 + f(z)).a in f");
  List.for_all(
    [Web.SyntaxTest.IsRecursive("f"), IsTailRecursive("f")], ~f=predicate =>
    agrees(
      "selection_preserves_recursion",
      selected,
      predicate,
      Web.SyntaxTest.predicate_fn(predicate, direct),
    )
  );
};

let programs = depth =>
  QCheck.make(
    ~print=((sugar, fn)) => sugar ++ "\nwith fun: " ++ fn,
    QCheck.Gen.(
      int_range(1, depth)
      >>= QCheck_Util.gen_sugar_and_fun(~modules=true, ~value_parameter=true)
    ),
  );

let grader_agrees_with_statics =
  QuickAndSlow.law(
    ~quick=3,
    ~count=300,
    ~slow_cases=programs(3),
    "recursive as in Hazel, with the function sugar and without",
    programs(1),
    ((sugar, fn)) => {
      let body = sugar;
      let (sugar, fn) = (AtOnce.exp(sugar), AtOnce.exp(fn));
      recursion_matches_fixpoints(sugar, fn)
      && same_grades("expansion_preserves_grades", names, sugar, fn)
      && type_path_preserves_grades(body)
      && selection_preserves_recursion(body);
    },
  );

let tests = (
  "SyntaxTest",
  grader_agrees_with_statics
  @ [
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
      "A capitalized module name refers to the recursive function",
      "module F(x:Int) = if x == 0 then {let v=1} else F(x - 1) in F(3).v",
      [
        (IsRecursive("F"), true),
        (IsTailRecursive("F"), true),
        (VarApplied("F"), true),
      ],
    ),
    test_predicates(
      "Projecting from a recursive module call is not a tail call",
      "{ module F(x:Int) = {let v=F(x).v} }",
      [(IsRecursive("F"), true), (IsTailRecursive("F"), false)],
    ),
    test_predicates(
      "A constructor in the module function can shadow its name",
      "module F(x:Int) = type T = + F(Int) in F(x) in F",
      [(IsRecursive("F"), false), (VarApplied("F"), false)],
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
    /* Statics counts no variables (None) in a pattern with a tuple inside an
       entry, so the let is not recursive, and this f(x) is an outer f. */
    test_predicates(
      "Functions for a tuple pattern inside an entry are not recursive",
      "let (a=(f, g)) = (fun x -> f(x), fun x -> x) in f",
      [(IsRecursive("f"), false), (IsRecursive("g"), false)],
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
      "Only the selected function determines tail recursion",
      "let f = (a=fun x -> f(x), b=fun x -> 1 + f(x)).a in f",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), true)],
    ),
    test_predicates(
      "The unselected function does not define the name",
      "let f = (a=fun x -> x, b=fun x -> f(x)).a in f",
      [(IsRecursive("f"), false)],
    ),
    test_predicates(
      "Passing the name in a type path is neither recursion nor a call",
      "module G(y:Int -> Int) = {type T = Int} in let f(x:Int) : Int = (x : G(f).T) in f",
      [(IsRecursive("f"), false), (VarApplied("f"), false)],
    ),
    test_predicates(
      "A type path does not disqualify a tail call",
      "module G(y:Int -> Int) = {type T = Int} in let f(x:Int) : Int = if x == 0 then (x : G(f).T) else f(x - 1) in f(2)",
      [(IsTailRecursive("f"), true), (VarApplied("f"), true)],
    ),
    test_predicates(
      "A quoted reference does not apply the name",
      "of_alfa_exp $e end",
      [(VarApplied("$e"), false)],
    ),
    test_predicates(
      "A direct call applies the same name",
      "$e(1)",
      [(VarApplied("$e"), true)],
    ),
    test_predicates(
      "An ascription on the callee leaves the application",
      "(f : Int -> Int)(1)",
      [(VarApplied("f"), true)],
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
    /* The property does not show what is meant by these, only that the name
       is recursive if some function of it is. */
    test_predicates(
      "A function that wraps a recursive helper of its name is recursive",
      "let f(x) = (let f(y) = if y < 1 then 0 else f(y - 1) in f(x)) in f(3)",
      [(IsRecursive("f"), true), (IsTailRecursive("f"), true)],
    ),
    test_predicates(
      "An unrelated helper of the name does not decide",
      "let g = fun x -> (let go = fun y -> y in go(x)) in let go = fun n -> go(n - 1) in go(3)",
      [(IsRecursive("go"), true), (IsTailRecursive("go"), true)],
    ),
    test_predicates(
      "A function defined next to a value is not recursive",
      "let (f, n) = (fun x -> f(x), 3) in f",
      [(IsRecursive("f"), false), (IsNotRecursive("f"), true)],
    ),
    test_predicates(
      "Calling an earlier function of the name does not apply the later one",
      "let f = fun y -> y in let f = f(1) in f",
      [(VarApplied("f"), false)],
    ),
    test_predicates(
      "A livelit of the function's name is not a call of it",
      "let slider = fun x -> ^slider(50) in slider(1)",
      [(IsRecursive("slider"), false), (IsNotRecursive("slider"), true)],
    ),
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
