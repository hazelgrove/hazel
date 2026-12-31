open Util;
open Virtual_dom.Vdom;
open Node;

/* Generic grading primitives used by all kinds of exercises.

   Code-exercise-specific grading logic (test validation, mutation testing,
   syntax checks, impl grading, etc.) lives in [CodeGrading.re]. Tutorial
   grading lives in [TutorialGrading.re]. Each kind is free to plug its own
   reports into the common [score] / [percentage] currency defined here. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type percentage = float;
[@deriving (show({ with_path: false }), sexp, yojson)]
type points = float;
[@deriving (show({ with_path: false }), sexp, yojson)]
type score = (points, points);

let score_of_percent = (percent, max_points) => {
  let max_points = float_of_int(max_points);
  (percent *. max_points, max_points);
};

let score_view = ((earned: points, max: points)) => {
  div(
    ~attrs=[
      Attr.classes([
        "test-percent",
        Float.equal(earned, max) ? "all-pass" : "some-fail",
      ]),
    ],
    [text(sprintf("%.1f / %.1f pts", earned, max))],
  );
};

/* Shown while evaluation is still streaming so partial test maps are not
   presented as an authoritative grade. */
let pending_score_view = () => {
  div(~attrs=[Attr.classes(["test-percent", "pending"])], [text("…")]);
};

let percentage_view = (p: percentage) => {
  div(
    ~attrs=[
      Attr.classes([
        "test-percent",
        Float.equal(p, 1.) ? "all-pass" : "some-fail",
      ]),
    ],
    [text(sprintf("%.0f%%", 100. *. p))],
  );
};

/* Each executed test has a row. A surplus hint has no score or jump target. */
let with_hints = (~default, hints, results: option(Language.TestResults.t)) =>
  switch (results) {
  | None => []
  | Some({ statuses, total, _ }) =>
    ListUtil.zip_defaults(
      statuses,
      List.take(hints, total),
      Language.TestStatus.Indet,
      default,
    )
  };

let fraction_passed = (~passed, ~total) =>
  total == 0 ? 0. : float_of_int(passed) /. float_of_int(total);
