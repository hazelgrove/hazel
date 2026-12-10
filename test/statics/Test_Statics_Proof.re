open Alcotest;
open Test_Statics_Prelude;
open Language;

/* Helpers to check that the statics result for a given program
   contains a mark matching a supplied predicate, or that it contains
   no errors of interest. */
let has_mark = (pred: Mark.t => bool, map: Statics.Map.t): bool =>
  Id.Map.exists(
    (_, info: Info.t) => List.exists(~f=pred, Info.marks_of(info)),
    map,
  );

let no_mark = (pred: Mark.t => bool, map: Statics.Map.t): bool =>
  !has_mark(pred, map);

let expects_mark = (name: string, source: string, pred: Mark.t => bool) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(source);
      let s = statics(exp);
      Alcotest.check(bool, name, true, has_mark(pred, s));
    },
  );

let expects_no_mark = (name: string, source: string, pred: Mark.t => bool) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(source);
      let s = statics(exp);
      Alcotest.check(bool, name, true, no_mark(pred, s));
    },
  );

let is_free_var =
  fun
  | Mark.Free(_) => true
  | _ => false;

let is_expectation_mismatch =
  fun
  | Mark.ExpectationMismatch(_) => true
  | _ => false;

let tests = (
  "Statics.Proof",
  [
    /* --- Implication ------------------------------------------------- */
    /* `==>` types Bool × Bool → Bool: boolean operands are fine... */
    expects_no_mark(
      "==> accepts boolean operands",
      {|theorem t = true ==> true proof ? in t|},
      is_expectation_mismatch,
    ),
    /* ...non-boolean ones are a type error. */
    expects_mark(
      "==> rejects non-boolean operands",
      {|theorem t = 5 ==> true proof ? in t|},
      is_expectation_mismatch,
    ),
    /* --- Proofs are not values --------------------------------------- */
    /* (a) A theorem name is not a value, so naming it in expression
       position is a free variable. */
    expects_mark(
      "a theorem name in expression position is free",
      {|theorem t = true proof ? in t|},
      is_free_var,
    ),
    /* (b) ...so a `let` and a `theorem` of the same name don't collide:
       `t` in the body is the value 5, not the theorem. */
    expects_no_mark(
      "let-bound name and theorem name do not collide",
      {|let t = 5 in theorem t = true proof ? in t|},
      is_free_var,
    ),
  ],
);
