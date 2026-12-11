open Test_Statics_Prelude;
open FTemp;
open Typ;

let tests = (
  "Statics.Let",
  [
    synthesizes(
      "inexhaustive let synthesizes its body type (#1671)",
      {|let [x] = [1] in 1|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "exhaustive let synthesizes its body type",
      {|let x = [1] in 1|},
      Some(int()),
    ),
    /* #2742: when the definition fails to meet a partly annotated pattern,
       the unannotated variables still take their types from the definition. */
    synthesizes(
      "unannotated variable keeps its type when a sibling mismatches (#2742)",
      {|let t = (true, 1) in let (a : Int, b) = t in b|},
      Some(int()),
    ),
    reports_errors(
      2,
      "use of unannotated variable is checked when a sibling mismatches (#2742)",
      {|let t = (true, 1) in let (a : Int, b) = t in let s : String = b in s|},
    ),
  ],
);
