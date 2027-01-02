open Util;
open ProjectorBase;
open Language;

/* Shared rendering helpers for probe-like projectors (ProbeProj samples and
 * TableProj/TableRenderer cells): cutting a value to a budget of columns, and
 * the budgets that make a cut value wider or narrower. Width is measured in Unicode display
 * columns rather than byte length so wide-glyph values size correctly. */

let len_seg = (utility: utility, seg: Segment.t): int =>
  seg |> utility.seg_to_string |> Unicode.Width.columns_of_string;

let seg_of_exp = (utility: utility, exp: Exp.t): (Segment.t, int) => {
  let seg = utility.exp_to_seg(~inline=true, exp);
  (seg, len_seg(utility, seg));
};

let show = (utility: utility, available, exp) =>
  Abbreviate.abbreviate_exp(
    ~show_implicit_quantifiers=utility.show_implicit_quantifiers,
    ~render=seg_of_exp(utility),
    ~available,
    exp,
  );

let abbreviate = (utility, available, exp) => {
  let (e, _, w) = show(utility, available, exp);
  (e, w);
};

let abbreviated_seg_of = (utility, available, exp) => {
  let (_, s, w) = show(utility, available, exp);
  (s, w);
};

/* Which tokens of a printed value to draw as an error: those of an operation
   without a result, which the evaluator left in an error hole. */
let error_classes = (exp: Exp.t): (Id.t => list(string)) => {
  let ids = ref(Id.Set.empty);
  let add = more => ids := List.fold(more, ~init=ids^, ~f=Id.Set.add);
  let f_all = (continue, e: Exp.t) => {
    add(IdTagged.ids(e));
    continue(e);
  };
  let f_label = (continue, l: Label.t) => {
    add(IdTagged.ids(l));
    continue(l);
  };
  let f_eq = (eq: IdTagged.IdTag.t) => {
    add(eq.ids);
    eq;
  };
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | DynamicErrorHole(operation, _) =>
      ignore(Exp.map_term(~f_exp=f_all, ~f_label, ~f_eq, operation));
      e;
    /* Nothing else is such an operation. */
    | _ => continue(e)
    };
  ignore(Exp.map_term(~f_exp, exp));
  let ids = ids^;
  id => Id.Set.mem(ids, id) ? ["runtime-error"] : [];
};

let marked_seg_of = (utility, available, exp) => {
  let (e, s, w) = show(utility, available, exp);
  (s, w, error_classes(e));
};

let width_at = (utility: utility, exp: Exp.t, budget: int): int =>
  abbreviated_seg_of(utility, budget, exp) |> snd;

/* Given a passing lo, return a passing budget followed by a failure
   or the end of the interval. There may be several such boundaries:
   opening an earlier field can displace a later one and leave a gap.
   Bisection keeps a passing left end and never discards a failing right
   neighbour. Scanning for every crossing would print at every width. */
let rec passing_boundary = (pass: int => bool, lo: int, hi: int): int =>
  if (lo >= hi) {
    lo;
  } else {
    let mid = (lo + hi + 1) / 2;
    pass(mid)
      ? passing_boundary(pass, mid, hi) : passing_boundary(pass, lo, mid - 1);
  };

/* Bisects, as the shown width is not linear in the budget: Abbreviate cuts at
   discrete places. */
let budget_for_width = (utility: utility, ~width: int, exp: Exp.t): int => {
  let fits = budget => width_at(utility, exp, budget) <= width;
  let rec find_upper = (b: int): int =>
    b > 500 || !fits(b) ? b : find_upper(b * 2 + 1);
  passing_boundary(fits, width, find_upper(max(1, width)));
};

let wider_budget = (utility: utility, ~budget: int, exp: Exp.t): int => {
  let goal = width_at(utility, exp, budget) + 1;
  let (_, full) =
    seg_of_exp(
      utility,
      Abbreviate.full_value(
        ~show_implicit_quantifiers=utility.show_implicit_quantifiers,
        exp,
      ),
    );
  /* Cross a boundary to a wider rendering. A cut number can keep one
     width over hundreds of budgets. */
  let short = b => width_at(utility, exp, b) < goal;
  passing_boundary(short, goal - 1, full) + 1;
};

let narrower_budget = (utility: utility, ~budget: int, exp: Exp.t): int => {
  let goal = max(1, width_at(utility, exp, budget) - 1);
  let rec go = (b: int): int =>
    width_at(utility, exp, b) > goal && b > 0 ? go(b - 1) : b;
  go(goal);
};
