[@deriving (show({ with_path: false }), sexp, yojson)]
type specced = (Drv.Any.t, Drv.Any.t);
let show_linked: specced => string;
[@deriving (show({ with_path: false }), sexp, yojson)]
type map = Core.String.Map.t(specced);
[@deriving (show({ with_path: false }), sexp, yojson)]
type failure =
  | Mismatch(int, int)
  | FailMatch(specced)
  | NotEqual(specced, specced)
  | FailUnbox(specced, Drv.Any.cls)
  | FailTest(map, RuleSpec.test);
exception Unreachable;
type matches = Core.String.Map.t(list(specced));
let go_spec:
  ((matches, list(failure)), specced) => (matches, list(failure));
let go_test: (~matches: matches, map, RuleSpec.test) => option(failure);
type res = list(failure);
let all_partial_correct: res => option(specced);
let verify: (RuleSpec.t, (Drv.Exp.t, list(Drv.Exp.t))) => res;
let __print_all_specs_and_tests: unit => unit;
