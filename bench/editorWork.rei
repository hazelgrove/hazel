open Haz3lcore;
let settings: Language.CoreSettings.t;
let open_forms: list((string, string));
let let_chain: int => string;
let items: (~sep: string=?, string, string, int) => string;
let nested_functions: (~name: int => string, int) => string;
/* leaves is a power of two. */
let poly_placement: (~leaves: int, int) => string;
let check_poly_placement: (~leaves: int, int, Language.Exp.t) => unit;
let graph_module: string;

let edit_literal: int => string;
let sum_type: int => string;
let labeled_records: int => string;
let module_uses: (~members: int, ~uses: int) => string;
let annotated_nest: (~functions: int, ~depth: int) => string;
let zipper_of: string => Zipper.t;
let fresh_copy:
  (
    ~make: unit => Util.Id.t=?,
    ~renaming: ref(Util.Id.Map.t(Util.Id.t))=?,
    Zipper.t
  ) =>
  Zipper.t;
let statics:
  (~settings: Language.CoreSettings.t=?, ~is_dynamic_term: bool=?, Zipper.t) =>
  CachedStatics.t;
let syntax: (Zipper.t, CachedStatics.t) => CachedSyntax.t;
let take_work: unit => float;
let perform: (Zipper.t, list(Action.t)) => Zipper.t;
/* Total calls followed by the count for each named function in this bundle. */
let call_counts: (list(string), unit => unit) => array(int);
let function_calls: (unit => unit) => int;
let drawing_program: (~brackets: bool, string, int) => (string, string);
