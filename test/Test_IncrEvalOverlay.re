/* The editor's overlay list is unkeyed, so the incremental-evaluation
   overlay must keep its slot whether or not it has content: otherwise the
   projectors after it are rebuilt on each edit and a projector being dragged
   (a slider) loses its pointer capture (issue 3210). */
open Alcotest;
open Virtual_dom.Vdom;

let tests = (
  "IncrEvalOverlay",
  [
    test_case("keeps its slot without content", `Quick, () =>
      check(
        int,
        "one overlay node when nothing is pending",
        1,
        List.length(Web.CodeEditable.incr_eval_overlay(None)),
      )
    ),
    test_case("keeps its slot with content", `Quick, () =>
      check(
        int,
        "one overlay node when evaluation is pending",
        1,
        List.length(
          Web.CodeEditable.incr_eval_overlay(Some(Node.div([]))),
        ),
      )
    ),
  ],
);
