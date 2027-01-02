/* The sections of a tutorial lesson's .hzt text, before its programs are
   parsed. The format is documented in hazel-programs/tutorial/README.md. */
type marker =
  | Title
  | Prompt
  | Code
  | Test
  | Solution
  | Hint
  | Reference
  | Hints
  | Flags;

type t = list(HztText.section(marker));

let name_of: marker => string;
let parse: (~rel: string, string) => t;
let get: (t, marker) => option(HztText.section(marker));

/* A section's text, or `default` if the lesson has no such section. */
let body: (~default: string=?, t, marker) => string;

/* A section's text, if it is not blank. */
let optional: (t, marker) => option(string);

/* Decoded source lines of the starter, solution and tests. */
let program_lines:
  (~rel: string, string) => (list(string), list(string), list(string));

/* The program a lesson ends on: its solution, or the starter without one. */
let final_program: (~rel: string, string) => string;
