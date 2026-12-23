open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: SigTypeAbstractDecl,
  form_id: SigTypeAbstractDecl,
  abstract: ([typ("type"), space(), tpat("T")], []),
  explanation: "A type declaration without a definition in a signature hides the type member T: later members may mention T, a module of the signature must define T, and outside the module T is a type of its own, known only by its path M.T.",
  examples: [
    {
      sub_id: SigTypeAbstract1,
      term:
        mk_example(
          "module C : {\ntype T;\nlet zero : T;\nlet get : T -> Int\n} = {\ntype T = Int;\nlet zero = 0;\nlet get = fun t -> t\n} in C.get(C.zero)",
        ),
      message: "The signature hides that T is Int: C.zero has the hidden type C.T, so C.zero + 1 would be an error, while C.get(C.zero) is fine.",
    },
  ],
};
