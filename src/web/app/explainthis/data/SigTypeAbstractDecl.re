open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: SigTypeAbstractDecl,
  form_id: SigTypeAbstractDecl,
  abstract: ([typ("type"), space(), tpat("T")], []),
  explanation: "A signature can hide the definition of T. The module supplies that definition. Later items in the signature can use T, and outside the module you can refer to it as M.T.",
  examples: [
    {
      sub_id: SigTypeAbstract1,
      term:
        mk_example(
          "module C : {\ntype T;\nlet zero : T;\nlet get : T -> Int\n} = {\ntype T = Int;\nlet zero = 0;\nlet get = fun t -> t\n} in C.get(C.zero)",
        ),
      message: "C.zero has type C.T. You can call C.get(C.zero). Adding one to C.zero would be an error because the signature hides the choice of Int.",
    },
  ],
};
