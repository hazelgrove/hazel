open Example;
open ExplainThisForm;
open Haz3lcore;
let empty_hole_pat: form = {
  let explanation = "This pattern is still empty. Until it is filled, it is not known whether a value matches it, so evaluation stops here.";
  {
    id: EmptyHolePat,
    syntactic_form: [
      Grout({
        id: Id.mk(),
        shape: Convex,
      }),
    ],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};

let multi_hole_pat: form = {
  let explanation = "This pattern is not valid. Until it is corrected, it is not known whether a value matches it, so evaluation stops here.";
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
