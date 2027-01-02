open ExplainThisForm;
open Haz3lcore;

let empty_hole_template = (_sort, str, id): form => {
  let explanation =
    sprintf("This should be filled with %s to complete the program.", str);
  {
    id,
    syntactic_form: [Grout(Grout.mk(Convex))],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};

let multi_hole_explanation = name =>
  sprintf(
    "These pieces do not form one %s. Check whether an operator or delimiter is missing or misplaced.",
    name,
  );

let multi_hole_template = (sort, name, id): form => {
  let explanation = multi_hole_explanation(name);
  {
    id,
    syntactic_form: [sort("INVALID")],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};
