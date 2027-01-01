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
  explanation: "A module declaration in a signature declares a sub-module member with its own signature: a module matching the signature must define the sub-module, matching that signature. Paths reach its members, as `Outer.M.T`.",
  examples: [
    {
      sub_id: SigModule1,
      term:
        mk_example(
          "module Outer : {\nmodule Inner : { type T = Int; let x : T }\n} = {\nmodule Inner = { type T = Int; let x = 1 }\n} in\nlet y : Outer.Inner.T = Outer.Inner.x in y",
        ),
      message: "`Outer`'s signature declares a sub-module `Inner`. The path `Outer.Inner.T` reaches its type member `T`.",
    },
  ],
};
