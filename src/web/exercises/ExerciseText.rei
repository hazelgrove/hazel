/* Exercises-mode code and theorem exercises as .hzt text. The format is
   documented in hazel-programs/exercises/README.md; the section syntax is
   HztText's, shared with the tutorial lessons. */

/* The exercise a .hzt source describes; `rel` is its filename, which names
   it in error messages and gives its module name unless its @flags set
   `module=`. A file with @lemmas or @theorem is a theorem exercise, any
   other a code exercise. Requires @code, @solution and
   @test for code, @theorem for theorems. A malformed file fails with
   the filename, line and expected input. */
let of_text: (~rel: string, string) => Exercise.t;

/* Printing alone cannot preserve every incomplete edit. */
let code_to_text: CodeExercise.spec => string;

/* (filename, source) for "Export Exercise Module"; None if cancelled or for a derivation
   exercise, which has no text form. */
let to_file:
  (~confirm: string => bool, Exercise.t) => option((string, string));

/* "oddly-recursive.hzt" -> "Ex_OddlyRecursive", and back. */
let module_name_of: string => string;
let filename_of: string => string;

/* Normalize a module name so it is a single `@flags` token (no whitespace). */
let sanitize_module_name: string => string;
