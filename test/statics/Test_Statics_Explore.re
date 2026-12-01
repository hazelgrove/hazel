open Alcotest;
open Language;
open Test_Statics_Prelude;
open FTemp;
open Typ;

/* Ported from Nishant's explore-keyword branch. */

let all_marks = serialized => {
  parse_exp(serialized) |> statics |> errors |> List.concat_map(~f=snd);
};

let has_free = (name, marks) =>
  List.exists(
    ~f=
      fun
      | Mark.Free(v) => String.equal(v, name)
      | _ => false,
    marks,
  );

let tests = (
  "Statics.Explore",
  [
    fully_consistent_typecheck(
      "Explore assumes free variables in explored expression",
      "explore 1 + 2 + x end",
      Some(prod([])),
    ),
    fully_consistent_typecheck(
      "Explore steps see the assumed variables",
      "explore (1 + 2) * x proof from 1 + 2 do step end end",
      Some(prod([])),
    ),
    test_case(
      "Explore assumptions do not escape the expression",
      `Quick,
      () => {
        let marks = all_marks("explore 1 + x end; y");
        check(Alcotest.bool, "x is assumed", false, has_free("x", marks));
        check(Alcotest.bool, "y remains free", true, has_free("y", marks));
      },
    ),
  ],
);
