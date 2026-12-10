open ExplainThisForm;
open Example;

let tuple_example: example = {
  sub_id: DotTyp,
  term: mk_example({|type P = (x = Int, y = Bool) in
let a : P.x = 1 in a|}),
  message: "The type P.x is the type of P's element labeled x, which is Int.",
};

let module_example: example = {
  sub_id: ModuleDotTyp1,
  term: mk_example({|module M = { type T = Int } in
let x : M.T = 1 in x|}),
  message: "The type M.T is the type member T of module M, which is Int.",
};

let dot: group =
  singleton({
    id: DotTyp,
    syntactic_form: [typ("P"), dot_typ(), typ("x")],
    colorings: [],
    expandable_id: None,
    explanation: "Projects the type of a labeled element out of a labeled tuple type: the left side names the tuple type and the right side one of its labels.",
    examples: [tuple_example],
  });

let module_dot: group =
  singleton({
    id: ModuleDotTyp,
    syntactic_form: [typ("M"), dot_typ(), typ("T")],
    colorings: [],
    expandable_id: None,
    explanation: "Names a member of a module in a type. The left side is a path to the module: its name, a sub-module such as `M.P`, or a signature alias. The right side names one of its type members, or, in the middle of a longer path such as `M.P.T`, a sub-module. When the member is abstract in the module's signature, the path itself is the type: it is equal only to itself.",
    examples: [module_example],
  });
