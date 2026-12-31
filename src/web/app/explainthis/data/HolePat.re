open Example;
open ExplainThisForm;
open Haz3lcore;
let empty_hole_pat: form = {
  let explanation = "This pattern is still empty. Use a name to bind the value, or write `_` to accept any value and ignore it.";
  {
    id: EmptyHolePat,
    syntactic_form: [Grout(Grout.mk(Convex))],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};

let multi_hole_pat: form = {
  let explanation = "This pattern is not valid. Use a name to bind the value, or write `_` to accept any value and ignore it.";
  {
    id: MultiHolePat,
    syntactic_form: [pat("Invalid")],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};

let empty_hole: group = {
  id: EmptyHolePat,
  forms: [empty_hole_pat],
};

let multi_hole: group = {
  id: MultiHolePat,
  forms: [multi_hole_pat],
};
