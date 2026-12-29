/* An expression as a user sees or writes it: a goal, a fact or a part of
 * one, with each function value that is one of the program's definitions
 * written as the definition's name, and no closures. Every view of a
 * goal and every proof text the stepper writes takes one. */
[@deriving (show({with_path: false}), sexp, yojson)]
type t;

/* `e` closed and folded (`Definitions.fold`). Each node keeps the ids it
 * has in `e`, so a part of `e` is found by its id in what is shown. */
let fold: (Environment.t(Exp.t), Exp.t) => t;

/* Text the user wrote, shown back as it is. */
let as_written: Exp.t => t;

let exp: t => Exp.t;

/* A selector for `target` in `goal`, `Occurrence.generalize`d. */
let generalize:
  (
    ~statics: ProofStatics.t,
    ~env: Environment.t(Exp.t),
    ~index: int,
    t,
    Occurrence.t,
    Exp.t
  ) =>
  (t, int);
