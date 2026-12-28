open Haz3lcore;
let settings: Language.CoreSettings.t;
let slide: int => string;
let let_chain: int => string;
let items: (string, string, int) => string;
let nested_functions: (~name: int => string, int) => string;
let zipper_of: (~root: Language.Sort.t, string) => Zipper.t;
let fresh_copy: Zipper.t => Zipper.t;
let statics:
  (
    ~root: Language.Sort.t,
    ~settings: Language.CoreSettings.t=?,
    ~is_dynamic_term: bool=?,
    Zipper.t
  ) =>
  CachedStatics.t;
let syntax:
  (~root: Language.Sort.t, Zipper.t, CachedStatics.t) => CachedSyntax.t;
let prime: (~root: Language.Sort.t, Zipper.t) => unit;
let perform: (~root: Language.Sort.t, Zipper.t, list(Action.t)) => Zipper.t;
let move: list(Action.t);
let edit: list(Action.t);
