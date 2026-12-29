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

let abbreviate = (utility: utility, available: int, exp: Exp.t): (Exp.t, int) =>
  exp
  |> DHExp.strip_ascriptions
  |> Exp.map_term(~f_exp=(continue, exp) =>
       switch (Exp.term_of(exp)) {
       | Projector(_, e) => continue(e)
       | _ => continue(exp)
       }
     )
  |> (
    utility.show_implicit_quantifiers
      ? Fun.id : ImplicitQuantification.strip_exp
  )
  |> Abbreviate.abbreviate_exp(~available);

let abbreviated_seg_of =
    (utility: utility, available: int, exp: Exp.t): (Segment.t, int) => {
  let (abbr_exp, _length) = abbreviate(utility, available, exp);
  seg_of_exp(utility, abbr_exp);
};

let width_at = (utility: utility, exp: Exp.t, budget: int): int =>
  abbreviated_seg_of(utility, budget, exp) |> snd;

/* The largest budget from `lo` to `hi` that passes, or `lo` if none above it
   does. `pass` must fail at every budget above one where it fails. */
let rec last_passing = (pass: int => bool, lo: int, hi: int): int =>
  if (lo >= hi) {
    lo;
  } else {
    let mid = (lo + hi + 1) / 2;
    pass(mid)
      ? last_passing(pass, mid, hi) : last_passing(pass, lo, mid - 1);
  };

/* Bisects, as the shown width is not linear in the budget: Abbreviate cuts at
   discrete places. */
let budget_for_width = (utility: utility, ~width: int, exp: Exp.t): int => {
  let fits = budget => width_at(utility, exp, budget) <= width;
  let rec find_upper = (b: int): int =>
    b > 500 || !fits(b) ? b : find_upper(b * 2 + 1);
  last_passing(fits, width, find_upper(max(1, width)));
};

let wider_budget = (utility: utility, ~budget: int, exp: Exp.t): int => {
  let goal = width_at(utility, exp, budget) + 1;
  let (_, full) = seg_of_exp(utility, DHExp.strip_ascriptions(exp));
  /* The budget after the last that falls short of the goal. Bisected: a cut
     number can keep one width over hundreds of budgets. */
  let short = b => width_at(utility, exp, b) < goal;
  last_passing(short, goal - 1, full) + 1;
};

let narrower_budget = (utility: utility, ~budget: int, exp: Exp.t): int => {
  let goal = max(1, width_at(utility, exp, budget) - 1);
  let rec go = (b: int): int =>
    width_at(utility, exp, b) > goal && b > 0 ? go(b - 1) : b;
  go(goal);
};
