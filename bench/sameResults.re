/* Whether evaluating again with the cache gave what an evaluation from scratch
   gives: the final result, and the reports of the tests. The one comparison
   that perf_incr.re and the incremental laws in test/evaluator share. */

open Haz3lcore;
open Language;

/* A test in the program: what tells it from the others, and its name in a
   message */
type site = {
  key: string,
  name: unit => string,
};

type run = {
  result: Exp.t,
  /* in the order in which each test was last evaluated */
  tests: list((site, list(TestMap.instance_report))),
};

type difference = {
  /* "final result" or "test results" */
  what: string,
  /* the two, as far as they differ */
  detail: string,
};

/* A finished result in the form the evaluator returns it: functions
   substituted into, not closed over, so checked in substitution mode. In
   environment mode a substituted function would still step to a closure,
   and a finished program would count as indeterminate. */
let rec check_value = (~in_closure=?, env, d) =>
  ValueChecker.CV.transition(
    check_value,
    ~mode=`Substitution,
    ~in_closure?,
    env,
    d,
  );
let is_value = (exp: Exp.t): bool =>
  check_value(Environment.empty, exp) == ValueChecker.Value;

/* Literals are compared with (==), under which nan is not nan. Both sides
   computing nan at the same place is agreement, so each nan becomes the same
   free variable before comparing. No parse can produce this name (it has a
   space), and a free variable without an environment equals only a variable of
   the same name, so it matches nothing but another nan. */
let nan_marker = "same_results nan";
let without_nans = (exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Atom(Float(f)) when Float.is_nan(f) => {
        ...e,
        term: Var(nan_marker),
      }
    /* not a nan, whatever form it is: keep it, and look inside */
    | _ => continue(e)
    };
  TermBase.Exp.map_term(~f_exp, exp);
};

/* Equality.semantic takes every hole as equal to every other. But an
   unfinished result can hold a value inside a hole, which can be stale like
   any other, so here holes are the same only if what is in them is. */
let equality =
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_unknown_provenance: false,
  });
let same_exp = (a: Exp.t, b: Exp.t): bool =>
  equality.exp(without_nans(a), without_nans(b));

/* --- What differs, for the message --- */

let show = (exp: Exp.t): string =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

/* Both texts from shortly before the first byte in which they differ, or from
   the start if they do not. Cut between characters, as the output is read as
   UTF-8. */
let excerpts = (a: string, b: string): (string, string) => {
  let shorter = min(String.length(a), String.length(b));
  let rec first_difference = i =>
    i < shorter && a.[i] == b.[i] ? first_difference(i + 1) : i;
  let start = a == b ? 0 : max(0, first_difference(0) - 40);
  let rec boundary = (s, i) =>
    i > 0 && i < String.length(s) && Char.code(s.[i]) land 0xC0 == 0x80
      ? boundary(s, i - 1) : min(i, String.length(s));
  let cut = s => {
    let from = boundary(s, start);
    let until = boundary(s, start + 160);
    (from > 0 ? "..." : "")
    ++ String.sub(s, from, until - from)
    ++ (until < String.length(s) ? "..." : "");
  };
  (cut(a), cut(b));
};
let quote = s => "`" ++ s ++ "`";
let excerpt = (exp: Exp.t): string => {
  let text = show(exp);
  quote(fst(excerpts(text, text)));
};

let versus = (scratch: string, incr: string): string =>
  Printf.sprintf("%s from scratch, %s with the cache", scratch, incr);

let show_both = (scratch: Exp.t, incr: Exp.t): string => {
  let (a, b) = (show(scratch), show(incr));
  if (a == b) {
    "both print as " ++ excerpt(scratch);
  } else {
    let (a, b) = excerpts(a, b);
    versus(quote(a), quote(b));
  };
};

let result_difference = (~same, scratch: Exp.t, incr: Exp.t): option(string) => {
  let finished = e => is_value(e) ? "finished" : "unfinished";
  let (a, b) = (finished(scratch), finished(incr));
  if (a != b) {
    Some(versus(a, b) ++ ": " ++ show_both(scratch, incr));
  } else if (!same(scratch, incr)) {
    Some(show_both(scratch, incr));
  } else {
    None;
  };
};

/* The first test in which the runs differ, if any. Every instance counts,
   including repeated executions of the same test. */
let tests_difference = (~same, scratch: run, incr: run): option(string) => {
  let rec instances =
          (
            n,
            reports: list(TestMap.instance_report),
            others: list(TestMap.instance_report),
          ) =>
    switch (reports, others) {
    | ([], []) => None
    | ([a, ..._], [b, ..._]) when a.status != b.status =>
      let (a, b) = TestStatus.(to_string(a.status), to_string(b.status));
      Some(Printf.sprintf("run %d is %s", n, versus(a, b)));
    | ([a, ..._], [b, ..._]) when !same(a.exp, b.exp) =>
      Some(Printf.sprintf("run %d is %s", n, show_both(a.exp, b.exp)))
    | ([a, ..._], [b, ..._]) when a.hint != b.hint =>
      let hint = Option.value(~default="none");
      Some(
        Printf.sprintf(
          "run %d has the hint %s",
          n,
          versus(hint(a.hint), hint(b.hint)),
        ),
      );
    | ([_, ...reports], [_, ...others]) =>
      instances(n + 1, reports, others)
    | ([], [_, ..._])
    | ([_, ..._], []) =>
      let count = rest => string_of_int(n - 1 + List.length(rest));
      Some("runs: " ++ versus(count(reports), count(others)));
    };
  let rec go = (tests, others) =>
    switch (tests, others) {
    | ([], []) => None
    | ([(site, reports), ...tests], [(other, other_reports), ...others]) =>
      if (site.key != other.key) {
        Some(
          "another test evaluated: " ++ versus(site.name(), other.name()),
        );
      } else {
        switch (instances(1, reports, other_reports)) {
        | Some(what) => Some(site.name() ++ ": " ++ what)
        | None => go(tests, others)
        };
      }
    | ([(site, _), ..._], []) =>
      Some(site.name() ++ ": evaluated only from scratch")
    | ([], [(site, _), ..._]) =>
      Some(site.name() ++ ": evaluated only with the cache")
    };
  go(scratch.tests, incr.tests);
};

/* ~same: for a law that asks for more than same_exp does */
let difference =
    (~same=same_exp, ~scratch: run, incr: run): option(difference) =>
  switch (result_difference(~same, scratch.result, incr.result)) {
  | Some(detail) =>
    Some({
      what: "final result",
      detail,
    })
  | None =>
    Option.map(
      detail =>
        {
          what: "test results",
          detail,
        },
      tests_difference(~same, scratch, incr),
    )
  };
