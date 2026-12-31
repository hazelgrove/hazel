let filename = "haz3l-demo";

/* Code and theorem exercises are the .hzt text in hazel-programs/exercises/
   (format in its README.md), copied next to src/web/dune and embedded here
   as (filename, contents); ExerciseText parses them lazily on first use.
   Adding an exercise means adding its file and a line here. */
let sources: list((string, string)) = [
  ("oddly-recursive.hzt", [%blob "../../oddly-recursive.hzt"]),
  ("recursive-fibonacci.hzt", [%blob "../../recursive-fibonacci.hzt"]),
  ("reverse-reverse.hzt", [%blob "../../reverse-reverse.hzt"]),
];

/* The store and the grader both look up exercises by ID. */
let load = sources => {
  let exercises =
    List.map(sources, ~f=((rel, text)) => ExerciseText.of_text(~rel, text))
    @ [Ex_EvaluationDerivation.exercise];
  let ids = List.map(exercises, ~f=Exercise.id_of);
  switch (List.find_a_dup(ids, ~compare=Haz3lcore.Id.compare)) {
  | None => exercises
  | Some(id) =>
    failwith("Duplicate exercise ID " ++ Haz3lcore.Id.to_string(id))
  };
};

/* Exercise order is this list's order. Derivation exercises have no text
   form yet and stay OCaml modules. Parsed lazily on first use so CLI
   commands that link Web (such as `hazel run`) do not parse bundled
   exercises at module initialization. */
let exercises_lazy: Lazy.t(list(Exercise.t)) = lazy(load(sources));

let exercises = (): list(Exercise.t) => Lazy.force(exercises_lazy);
