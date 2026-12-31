let filename = "haz3l-demo";
let exercises: list(Exercise.t) = [
  Ex_OddlyRecursive.exercise,
  Ex_RecursiveFibonacci.exercise,
  Ex_ReverseReverse.exercise,
  Ex_EvaluationDerivation.exercise,
];
/* Code and theorem exercises are the .hzt text in hazel-programs/exercises/
   (format in its README.md), copied next to src/web/dune and embedded here
   as (filename, contents); ExerciseText parses them lazily on first use.
   Adding an exercise means adding its file and a line here. */
let sources: list((string, string)) = [
  ("oddly-recursive.hzt", [%blob "../../oddly-recursive.hzt"]),
  ("recursive-fibonacci.hzt", [%blob "../../recursive-fibonacci.hzt"]),
  ("reverse-reverse.hzt", [%blob "../../reverse-reverse.hzt"]),
];
