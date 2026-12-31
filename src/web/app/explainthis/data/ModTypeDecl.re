open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: ModTypeDecl,
  form_id: ModTypeDecl,
  abstract: (
    [
      exp("type"),
      space(),
      tpat("T"),
      space(),
      operator(Exp, "="),
      space(),
      typ("ty"),
    ],
    [],
  ),
  explanation: "A type definition in a module defines a type alias available to the definitions below it.",
  examples: [
    {
      sub_id: ModType1,
      term: mk_example("let m = {\ntype T = Int;\nlet x : T = 5\n} in m.x"),
      message: "A module with a type alias `T` for `Int`, used to annotate the member `x`.",
    },
  ],
};
