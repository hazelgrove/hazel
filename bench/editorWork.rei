open Haz3lcore;
let settings: Language.CoreSettings.t;
let let_chain: int => string;
let items: (string, string, int) => string;
let nested_functions: (~name: int => string, int) => string;
let zipper_of: string => Zipper.t;
let fresh_copy:
  (
    ~mk_id: unit => Util.Id.t=?,
    ~renaming: ref(Util.Id.Map.t(Util.Id.t))=?,
    Zipper.t
  ) =>
  Zipper.t;
let statics:
  (~settings: Language.CoreSettings.t=?, ~is_dynamic_term: bool=?, Zipper.t) =>
  CachedStatics.t;
let syntax: (Zipper.t, CachedStatics.t) => CachedSyntax.t;
let prime: Zipper.t => unit;
let perform: (Zipper.t, list(Action.t)) => Zipper.t;
let move: list(Action.t);
let edit: list(Action.t);
let function_calls: (unit => unit) => int;
