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
    Option.equal(String.equal, Pat.get_var(p), Some(name))
    && List.mem(Exp.free_vars(def), name, ~equal=String.equal);
  let found = ref(false);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Let(_, { term: FixF(p, def, _), _ }, _) =>
      let recursive =
        switch (Pat.strip_wrappers(p).term, Exp.strip_wrappers(def).term) {
        | (Tuple(ps), Tuple(defs)) =>
          List.exists2_exn(ps, defs, ~f=(p, def) =>
            uses_itself(TupleEntry.value(p), TupleEntry.value(def))
          )
        /* any other let defines one name */
        | _ => uses_itself(p, def)
        };
      found := found^ || recursive;
    /* only the lets that are fixpoints are looked for */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, elab));
  found^;
};

let grader_agrees_with_statics =
  QuickAndSlow.law(
    ~quick=15,
    ~count=300,
    "recursive as in Hazel, with the function sugar and without",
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
        agree(IsRecursive(name), elaborates_to_fixpoint(name, fn))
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
  grader_agrees_with_statics
  @ [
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
