open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: SigTypeDecl,
  form_id: SigTypeDecl,
  abstract: (
    [
      typ("type"),
      space(),
      tpat("T"),
      space(),
      operator(Typ, "="),
      space(),
      typ("ty"),
    ],
    [],
  ),
  explanation: "A type declaration in a signature declares a type that the items below it can use. Note: whether the module defines the type too is not checked. See the Modules documentation for details.",
  examples: [
    {
      sub_id: SigType1,
      term:
        mk_example(
          "let m : {\ntype T = Int;\nlet x : T\n} = {\ntype T = Int;\nlet x = 5\n} in m",
        ),
      message: "A signature with a type member T equal to Int, used to annotate member x. The module's own `type T = Int` is checked against it.",
    },
  ],
};
