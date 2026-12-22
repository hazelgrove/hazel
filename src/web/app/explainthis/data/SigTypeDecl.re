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
  explanation: "A type declaration in a signature defines a type alias for the rest of the signature: the declarations after it can use its name for its definition. The module itself is not checked to declare the type.",
  examples: [
    {
      sub_id: SigType1,
      term:
        mk_example(
          "let m : {\ntype T = Int;\nlet x : T\n} = {\ntype T = Int;\nlet x = 5\n} in m",
        ),
      message: "A signature with a type alias T for Int used to annotate field x, so x must be an Int.",
    },
  ],
};
