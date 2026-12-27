open Haz3lcore;
let settings: Language.CoreSettings.t;
let let_chain: int => string;
let items: (string, string, int) => string;
let nested_functions: (~name: int => string, int) => string;
let zipper_of: string => Zipper.t;
let fresh_copy: Zipper.t => Zipper.t;
let statics:
  (~settings: Language.CoreSettings.t=?, ~is_dynamic_term: bool=?, Zipper.t) =>
  CachedStatics.t;
let syntax: (Zipper.t, CachedStatics.t) => CachedSyntax.t;
let prime: Zipper.t => unit;
let perform: (Zipper.t, list(Action.t)) => Zipper.t;
let move: list(Action.t);
let edit: list(Action.t);

type definition =
  | Members
  | Elements
  | Rows
  | Rules
  | Bindings
  | MemberBindings
  | BindingsToRules
  | LocalRows
  | LocalElements
  | LocalRules
  | MemberLocalRows
  | InlineLocalRows;
let definitions: list(definition);
let name: definition => string;
let literal: int => string;
let local_body: int => string;
let member_function: int => string;
let definition: (definition, int) => string;
let function_calls: (unit => unit) => int;
