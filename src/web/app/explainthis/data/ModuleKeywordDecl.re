open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: ModuleKeywordDecl,
  form_id: ModuleKeywordDecl,
  abstract: (
    [
      exp("module"),
      space(),
      exp("M"),
      space(),
      operator(Exp, "="),
      space(),
      exp("e"),
    ],
    [],
  ),
  explanation: "A module declaration inside a module body defines a nested module, exported as a member, as a let declaration defines a value, except that the name may be capitalized. Paths reach its members: `Outer.Inner.x`, and `Outer.Inner.T` in a type.",
  examples: [
    {
      sub_id: ModuleKeywordDecl1,
      term:
        mk_example(
          "let m = {\nmodule Inner = {\nlet x = 1\n};\nlet y = Inner.x\n} in m.y",
        ),
      message: "A nested module declaration. Inner is defined inside a module and its member x is accessed via dot notation.",
    },
  ],
};
