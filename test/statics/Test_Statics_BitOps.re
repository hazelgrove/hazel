open Test_Statics_Prelude;
open Alcotest;
open Language;
open FTemp;
open Typ;

/* The bit operations type as integer operations: Int by default, SInt
   or Nat under `use`, and still Int under `use Float` (Float has no bit
   operations). Rotation needs a fixed width, so it is a BadOperator
   except on SInt; complement is one on Nat. */
let has_bad_operator = (name, serialized, msg) =>
  test_case(
    name,
    `Quick,
    () => {
      let marks =
        errors(statics(parse_exp(serialized))) |> List.concat_map(~f=snd);
      check(
        Alcotest.bool,
        serialized ++ " reports BadOperator(" ++ msg ++ ")",
        true,
        List.exists(marks, ~f=m => equal_mark(m, BadOperator(msg))),
      );
    },
  );

let tests = (
  "Statics.BitOps",
  [
    fully_consistent_typecheck("bitwise and is Int", "6 & 3", Some(int())),
    fully_consistent_typecheck("bitwise or is Int", "6 .|. 3", Some(int())),
    fully_consistent_typecheck("bitwise xor is Int", "6 ~ 3", Some(int())),
    fully_consistent_typecheck("complement is Int", "~6", Some(int())),
    fully_consistent_typecheck("shift left is Int", "1 << 3", Some(int())),
    fully_consistent_typecheck("shift right is Int", "8 >> 1", Some(int())),
    fully_consistent_typecheck(
      "mixed with arithmetic",
      "let x = 5 in (x & 1) + (x >> 1) * 2",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "a mask test is Bool",
      "let flags = 6 in flags & 2 != 0",
      Some(bool()),
    ),
    fully_consistent_typecheck(
      "SInt under use SInt",
      "use SInt in (6 & 3) .|. ~1",
      Some(sint()),
    ),
    fully_consistent_typecheck(
      "rotation under use SInt",
      "use SInt in (1 <<> 3) ~ (8 <>> 1)",
      Some(sint()),
    ),
    fully_consistent_typecheck(
      "Nat under use Nat",
      "use Nat in (12 ~ 10) << 2",
      Some(nat()),
    ),
    fully_consistent_typecheck(
      "still Int under use Float",
      "use Float in 6 & 3",
      Some(int()),
    ),
    has_bad_operator(
      "rotation is undefined on Int",
      "1 <<> 3",
      Operators.no_rotation,
    ),
    has_bad_operator(
      "rotation is undefined on Nat",
      "use Nat in 8 <>> 1",
      Operators.no_rotation,
    ),
    has_bad_operator(
      "complement is undefined on Nat",
      "use Nat in ~6",
      "Cannot complement a natural number: the complement of n is -n - 1",
    ),
    inconsistent_typecheck(
      "a Float operand is a type error",
      parse_exp("1.5 & 1"),
    ),
    inconsistent_typecheck(
      "complement of a Float is a type error",
      parse_exp("~1.5"),
    ),
    inconsistent_typecheck(
      "Bool operands are type errors",
      parse_exp("true .|. false"),
    ),
  ],
);
