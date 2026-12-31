/* The text formatted as the editor would format it: read into pieces, laid out
   at `width` columns and printed. Text inside strings and comments keeps its
   spaces. A missing operand is written as `implicit_hole`, a missing operator
   as a marker of its own. `None` if the text cannot be read. */
let format: (~implicit_hole: string, ~width: int, string) => option(string);
