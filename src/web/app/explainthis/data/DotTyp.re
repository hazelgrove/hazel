open ExplainThisForm;
open Example;

let tuple_example: example = {
  sub_id: DotTyp,
  term: mk_example({|type P = (x = Int, y = Bool) in
let a : P..x = 1 in a|}),
  message: "The type P..x is the type of P's element labeled x, which is Int.",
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
    syntactic_form: [typ("P"), mk_monotile(DoubleDot, Typ), label("x")],
    colorings: [],
    expandable_id: None,
    explanation: "Two dots select from a type. In a labeled tuple type, P..x gives the type of the field x. In a signature, S..T gives the definition of its type member T.",
    examples: [tuple_example],
  });

let module_dot: group =
  singleton({
    id: ModuleDotTyp,
    syntactic_form: [typ("M"), dot_typ(), label("T")],
    colorings: [],
    expandable_id: None,
    explanation: "A single dot selects a member of a module. In M.P.T, P names a submodule of M and T names a type defined by P. Use two dots to select from a type.",
    examples: [module_example],
  });
