open Util;

/* Semantic information gathered during evaluation. This aspirationally
 * unifies all evaluator output, in the same sense as Statics does for
 * static information gathering, but right now it specifically handles
 * sample gathering for probe projectors */

module Info = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    samples: list(Sample.t),
    line: Shown.line,
    shown: Shown.t,
  };
};

module Map = {
  /* holds FINALIZED maps (eval order) so lookup is a plain find — see Sample.Map.finalize */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Sample.Map.t;
  let empty: t = Sample.Map.empty;
  let mk: t => t = Fn.id;
  let lookup = (id, map: t) => Id.Map.find(map, id);
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  probe_map: Sample.Map.t,
  test_results: TestResults.t,
  theorems: list((Id.t, string, Environment.t(Exp.t), Exp.t)),
};

/* See Dynamics.rei. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type run =
  | Unsettled
  | Stopped
  | Finished(Sample.targets);
