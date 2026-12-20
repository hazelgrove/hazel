/* Grades a submitted exercise file against the built-in exercise specs.
   Both write to `output`, or to stdout when it is None. */

let grade_json: (string, option(string)) => unit;
let grade_report: (string, option(string)) => unit;
