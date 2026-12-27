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
  explanation: "A type declaration with an equals sign specifies the definition that the module must provide. Later declarations can use the type by name.",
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
