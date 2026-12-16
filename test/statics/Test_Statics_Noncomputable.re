open Alcotest;
open Test_Statics_Prelude;
open Language;

let quantifier_warnings = (map: Statics.Map.t): int =>
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    Info.warnings_of(info) @ acc
  )
  |> List.count(
       ~f=
         fun
         | Warning.Exp(QuantifierOutsideTheorem) => true
         | Pat(_)
         | TPat(_)
         | Typ(_) => false,
     );

let compare_fun_errors = (map: Statics.Map.t): int =>
  errors(map)
  |> List.concat_map(~f=snd)
  |> List.count(
       ~f=
         fun
         | Mark.CompareFun(_) => true
         | _ => false,
     );

/* What the stepper and result editors run: their terms may come from a
   theorem's statement or proof. */
let statics_stepper = term =>
  fst(
    Statics.mk(
      ~in_theorem=true,
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      term,
    ),
  );

let statics_cached_stepper = term =>
  Haz3lcore.CachedStatics.init_from_term(
    ~settings=CoreSettings.on,
    ~is_dynamic_term=true,
    term,
  ).
    info_map;

let check_count =
    (~statics_of=statics, count, name: string, source: string, expected) =>
  test_case(name, `Quick, () =>
    Alcotest.check(
      int,
      name,
      expected,
      count(statics_of(parse_exp(source))),
    )
  );

let warns = (~statics_of=?, name, source, expected) =>
  check_count(~statics_of?, quantifier_warnings, name, source, expected);

let compares_fun = (~statics_of=?, name, source, expected) =>
  check_count(~statics_of?, compare_fun_errors, name, source, expected);

let no_errors = (name: string, source: string) =>
  test_case(name, `Quick, () =>
    Alcotest.check(
      list(testable_issue),
      name,
      [],
      List.map(
        ~f=((_, ms)) => Marks(ms),
        errors(statics(parse_exp(source))),
      ),
    )
  );

let tests = (
  "Statics.Noncomputable",
  [
    warns("bare forall warns", {|forall x -> x == x|}, 1),
    compares_fun(
      "forall over Int == is no function comparison",
      {|forall x -> x == x|},
      0,
    ),
    no_errors("bare forall is not an error", {|forall x -> x == x|}),
    warns("bare exists warns", {|exists x -> x == x|}, 1),
    no_errors(
      "exists over Int in a theorem statement is not an error",
      {|theorem t = exists (k : Int) -> 2 * k == 6 proof ? in 0|},
    ),
    warns(
      "exists in a theorem statement is quiet",
      {|theorem t = exists (k : Int) -> 2 * k == 6 proof ? in 0|},
      0,
    ),
    warns(
      "forall in a let body warns",
      {|let p = forall x -> x == x in p|},
      1,
    ),
    warns(
      "forall in a theorem statement is quiet",
      {|theorem t = forall x -> x == x proof at x == x do rewrite refl end end in 0|},
      0,
    ),
    no_errors(
      "forall in a theorem statement is not an error",
      {|theorem t = forall x -> x == x proof at x == x do rewrite refl end end in 0|},
    ),
    warns(
      "forall after a theorem's `in` warns",
      {|theorem t = true proof ? in forall x -> true|},
      1,
    ),
    compares_fun(
      "function == outside a theorem is a type error",
      {|(fun x -> x) == (fun x -> x)|},
      1,
    ),
    compares_fun(
      "function != outside a theorem is a type error",
      {|(fun x -> x) != (fun x -> x)|},
      1,
    ),
    no_errors(
      "function == in a theorem statement is not an error",
      {|theorem t = (fun x -> x + 1) == (fun x -> 1 + x) proof ? in 0|},
    ),
    no_errors(
      "function != in a theorem statement is not an error",
      {|theorem t = (fun x -> x + 1) != (fun x -> 1 + x) in 0|},
    ),
    warns(
      "let before theorem: only the outer forall warns",
      {|let p = forall x -> x == x in theorem t = forall y -> y == y proof ? in 0|},
      1,
    ),
    warns(
      "nested theorem inside theorem statement is quiet",
      {|theorem t1 = (theorem t2 = forall x -> x == x in forall y -> y == y) in 0|},
      0,
    ),
    no_errors(
      "nested theorem inside theorem statement is not an error",
      {|theorem t1 = (theorem t2 = forall x -> x == x in forall y -> y == y) in 0|},
    ),
    warns(
      "chained theorems: only forall after final in warns",
      {|theorem t1 = forall x -> x == x in theorem t2 = forall y -> y == y in forall z -> z == z|},
      1,
    ),
    warns(
      "malformed theorem pattern: forall in statement is quiet",
      {|theorem 1 = forall x -> x == x in 0|},
      0,
    ),
    compares_fun(
      "malformed theorem pattern: function == in statement is no CompareFun",
      {|theorem 1 = (fun x -> x) == (fun x -> x) in 0|},
      0,
    ),
    warns(
      "autolabeled singleton tuple in theorem: forall is quiet",
      {|let f : (a=Bool) -> Bool = fun (a=b) -> b in theorem t = f(forall x -> x == x) in 0|},
      0,
    ),
    no_errors(
      "autolabeled singleton tuple in theorem: function == is not an error",
      {|let f : (a=Bool) -> Bool = fun (a=b) -> b in theorem t = f((fun x -> x) == (fun x -> x)) in 0|},
    ),
    warns(
      "forall inside a proof is quiet",
      {|theorem t = true proof at (forall x -> x == x) do rewrite refl end end in 0|},
      0,
    ),
    warns(
      ~statics_of=statics_stepper,
      "stepper: bare forall is quiet",
      {|forall x -> x == x|},
      0,
    ),
    compares_fun(
      ~statics_of=statics_stepper,
      "stepper: function == is not an error",
      {|(fun x -> x) == (fun x -> x)|},
      0,
    ),
    compares_fun(
      ~statics_of=statics_stepper,
      "stepper: function != is not an error",
      {|(fun x -> x) != (fun x -> x)|},
      0,
    ),
    warns(
      ~statics_of=statics_cached_stepper,
      "stepper (cached): bare forall is quiet",
      {|forall x -> x == x|},
      0,
    ),
    compares_fun(
      ~statics_of=statics_cached_stepper,
      "stepper (cached): function == is not an error",
      {|(fun x -> x) == (fun x -> x)|},
      0,
    ),
    /* `Statics.mk` is memoized; `in_theorem` must be part of the key. */
    test_case(
      "the cell still warns after the stepper's run",
      `Quick,
      () => {
        let e = parse_exp({|forall x -> x == x|});
        Alcotest.check(
          int,
          "stepper",
          0,
          quantifier_warnings(statics_stepper(e)),
        );
        Alcotest.check(int, "cell", 1, quantifier_warnings(statics(e)));
      },
    ),
  ],
);
