open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: SigTypeAbstractDecl,
  form_id: SigTypeAbstractDecl,
  abstract: ([typ("type"), space(), tpat("T")], []),
  explanation: "A signature can declare a type T without revealing its definition. Later members may use T. A module M that implements the signature must supply T. Outside M you can refer to that type as M.T.",
  examples: [
    {
      sub_id: SigTypeAbstract1,
      term:
        mk_example(
          "module C : {\ntype T;\nlet zero : T;\nlet get : T -> Int\n} = {\ntype T = Int;\nlet zero = 0;\nlet get = fun t -> t\n} in C.get(C.zero)",
        ),
      message: "C.zero has type C.T. The signature hides that C.T is Int, so C.zero + 1 is an error. C.get accepts C.T and returns an Int.",
    },
  ],
};
