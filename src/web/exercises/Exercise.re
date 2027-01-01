/* The common interface for an exercise, across all kinds.

   Code-exercise-specific logic (points, hidden tests, stitching, etc.) lives
   in [CodeExercise.re]. Derivation- and Theorem-specific logic lives in
   [DerivationExercise.re] and [TheoremExercise.re] respectively. This module
   is just the thin dispatcher that unifies them. */

/* Code and theorem exercises come from .hzt files. Derivations are OCaml modules. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Code(CodeExercise.spec)
  | Derivation(DerivationExercise.spec)
  | Theorem(TheoremExercise.spec);

let id_of = (e: t): Haz3lcore.Id.t =>
  switch (e) {
  | Code(s) => s.id
  | Derivation(s) => s.id
  | Theorem(s) => s.id
  };

let title_of = (e: t): string =>
  switch (e) {
  | Code(s) => s.title
  | Derivation(s) => s.title
  | Theorem(s) => s.title
  };
