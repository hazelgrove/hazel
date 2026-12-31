open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: SigModuleDecl,
  form_id: SigModuleDecl,
  abstract: (
    [
      typ("module"),
      space(),
      pat("M"),
      space(),
      operator(Typ, ":"),
      space(),
      typ("S"),
    ],
    [],
  ),
  explanation: "A module declaration in a signature specifies the signature of a module inside the module, whose name may be capitalized.",
  examples: [
    {
      sub_id: SigModule1,
      term:
        mk_example(
          "module Outer : {\nmodule Inner : { let x : Int }\n} = {\nmodule Inner = { let x = 1 }\n} in\nOuter.Inner.x",
        ),
      message: "Outer's signature declares a module Inner with a field x.",
    },
  ],
};
