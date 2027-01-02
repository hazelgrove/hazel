open Haz3lcore;
open ExplainThisForm;
open Example;

let filter_pause = (~p_id: Id.t, ~body_id: Id.t): Simple.t => {
  group_id: FilterPause,
  form_id: FilterPause,
  abstract:
    Simple.mk_2(("p", p_id), ("e_body", body_id), (p', e_body') =>
      [mk_pause([[space(), p', space()]]), linebreak(), e_body']
    ),
  explanation:
    sprintf(
      "Pause filter for stepper. The evaluation of all subexpressions within [*body*](%s) that match the [*pattern*](%s) will be paused during evaluation",
      body_id |> Id.to_string,
      p_id |> Id.to_string,
    ),
  examples: [
    {
      sub_id: FilterStep,
      term:
        mk_example(
          "eval (1 * 2) + (3 * 4) in\npause 2 + 12 in\n(1 * 2) + (3 * 4)",
        ),
      message: "The `eval` filter lets the stepper take `1 * 2` and `3 * 4` by itself, and the `pause` filter makes it wait when the expression becomes `2 + 12`, so the stepper stops first at `2 + 12`. Without the `eval` around it, `pause` would change nothing, because the stepper already waits at every step unless a filter says otherwise.",
    },
  ],
};

let filter_eval = (~p_id: Id.t, ~body_id: Id.t): Simple.t => {
  group_id: FilterEval,
  form_id: FilterEval,
  abstract:
    Simple.mk_2(("p", p_id), ("e_body", body_id), (p', e_body') =>
      [mk_eval([[space(), p', space()]]), linebreak(), e_body']
    ),
  explanation:
    sprintf(
      "Full evaluation filter for stepper. All subexpressions within [*body*](%s) that match the [*pattern*](%s) will get evaluated in one go",
      body_id |> Id.to_string,
      p_id |> Id.to_string,
    ),
  examples: [
    {
      sub_id: FilterEval,
      term: mk_example("eval (1 + 2) * (3 + 4) in\n(1 + 2) * (3 + 4) - 1"),
      message: "The `eval` filter evaluates what matches `(1 + 2) * (3 + 4)` in one go, including the two additions inside it. The stepper takes all of those steps by itself and stops first at `21 - 1`.",
    },
  ],
};

let filter_hide = (~p_id: Id.t, ~body_id: Id.t): Simple.t => {
  group_id: FilterHide,
  form_id: FilterHide,
  abstract:
    Simple.mk_2(("p", p_id), ("e_body", body_id), (p', e_body') =>
      [mk_hide([[space(), p', space()]]), linebreak(), e_body']
    ),
  explanation:
    sprintf(
      "Step hiding filter for stepper. The elimination of all language constructs (like binary operator `+` or `let .. = .. in`) within [*body*](%s) that match the [*pattern*](%s) will get skipped.",
      body_id |> Id.to_string,
      p_id |> Id.to_string,
    ),
  examples: [
    {
      sub_id: FilterHide,
      term: mk_example("hide 1 + 2 in\n(1 + 2) * (3 + 4)"),
      message: "The `hide` filter skips the step that matches `1 + 2`. The stepper takes that step by itself and stops first at `3 * (3 + 4)`.",
    },
  ],
};

let filter_debug = (~p_id: Id.t, ~body_id: Id.t): Simple.t => {
  group_id: FilterDebug,
  form_id: FilterDebug,
  abstract:
    Simple.mk_2(("p", p_id), ("e_body", body_id), (p', e_body') =>
      [mk_debug([[space(), p', space()]]), linebreak(), e_body']
    ),
  explanation:
    sprintf(
      "Debug filter for stepper. All matched sub-expression within [*body*](%s) that match the [*pattern*](%s) will be stepped through.",
      body_id |> Id.to_string,
      p_id |> Id.to_string,
    ),
  examples: [
    {
      sub_id: FilterDebug,
      term:
        mk_example(
          "eval (5 - 1) + (1 + 2 + 3) in\ndebug 1 + 2 + 3 in\n(5 - 1) + (1 + 2 + 3)",
        ),
      message: "The `eval` filter lets the stepper take steps by itself, but the `debug` filter makes it wait for each step inside `1 + 2 + 3`. The stepper takes `5 - 1` by itself and stops first at `4 + (1 + 2 + 3)`. From there, you take `1 + 2` and then `3 + 3` yourself, and the stepper also waits for you at the last step, `4 + 6`.",
    },
  ],
};
