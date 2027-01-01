open Example;
open ExplainThisForm;
open Haz3lcore;

let empty_hole_typ: form = {
  let explanation = "This marks a type that needs to be filled in.";
  {
    id: EmptyHoleTyp,
    syntactic_form: [Grout(Grout.mk(Convex))],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};

let multi_hole_typ: form =
  HoleTemplate.multi_hole_template(typ, "type", MultiHoleTyp);

let empty_hole: group = {
  id: EmptyHoleTyp,
  forms: [empty_hole_typ],
};

let multi_hole: group = {
  id: MultiHoleTyp,
  forms: [multi_hole_typ],
};
