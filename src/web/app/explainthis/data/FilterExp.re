open Haz3lcore;
open ExplainThisForm;
open Example;

let filter_hide_example = {
  sub_id: Filter(Hide),
  term:
    mk_example(
      {|# evaluate everything silently: no visible steps #
debug eval($e) in
let fib : Int -> Int = fun n ->
  case n
    | 0 => 1
    | 1 => 2
    | n => fib(n - 1) + fib(n - 2)
  end
in
# stop at application of fib function to a value #
debug stop(fib($v)) in
 # but do not show the evaluation of fib(2) #
debug hide(fib(2)) in
fib(3)|},
    ),
  message: "Here hide makes the next evaluation step of any expression matching the pattern invisible: the step still happens, it is just not shown. This is especially useful to un-stop expressions matched by an earlier stop or step filter, as with fib(2) above.",
};

let filter_eval_example = {
  sub_id: Filter(Eval),
  term: mk_example("debug eval(1 + 2) in\n(1 + 2) + (3 + 4)"),
  message: "Here eval means any expression matching the pattern 1 + 2 is evaluated to completion silently, while the rest of the program (like 3 + 4) still steps normally. Using the pattern $e would instead evaluate the whole program silently.",
};

let filter_stop_example = {
  sub_id: Filter(Stop),
  term:
    mk_example(
      {|# evaluate everything silently: no visible steps #
debug eval($e) in
let fib : Int -> Int = fun n ->
  case n
    | 0 => 1
    | 1 => 2
    | n => fib(n - 1) + fib(n - 2)
  end
in
 # stop at application of fib function to a value #
debug stop(fib($v)) in
fib(3)|},
    ),
  message: "Here stop pauses the stepper at any expression matching the pattern, then resumes the surrounding filter behavior immediately afterward.",
};

let filter_step_example = {
  sub_id: Filter(Step),
  term:
    mk_example(
      {|# evaluate everything silently: no visible steps #
debug eval($e) in
let fib : Int -> Int = fun n ->
  case n
    | 0 => 1
    | 1 => 2
    | n => fib(n - 1) + fib(n - 2)
  end
in
# step through the evaluation of fib(2), then resume previous behavior #
debug step(fib(2)) in
fib(3)|},
    ),
  message: "Here step tells the stepper to step through the evaluation of any expression matching the pattern. Once that expression finishes evaluating, the stepper resumes its previous stepping behavior.",
};

let pat = exp("pat");

let body = exp("e_body");

let filter_hide_exp = (~act_id: Id.t, ~pat_id: Id.t, ~body_id: Id.t): form => {
  let hide = exp("hide");
  let explanation =
    sprintf(
      "The stepper will [*skip-over/hide*](%s) the first step of evaluation of any expression that matches the [*pattern*](%s) inside [*body*](%s).",
      Id.to_string(act_id),
      Id.to_string(pat_id),
      Id.to_string(body_id),
    );
  let form = [
    mk_filter([[space(), hide, mk_ap_exp([[pat]]), space()]]),
    linebreak(),
    body,
  ];
  {
    id: FilterExp((Eval, One)),
    syntactic_form: form,
    colorings: [
      (Piece.id(hide), act_id),
      (Piece.id(pat), pat_id),
      (Piece.id(body), body_id),
    ],
    expandable_id: Some((Piece.id(hide), [hide])),
    explanation,
    examples: [filter_hide_example],
  };
};

let filter_action_exp = (act: Language.FilterAction.t): form => {
  id: FilterAction,
  syntactic_form: [Language.FilterAction.string_of_t(act) |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "Filter action: must be one of eval, hide, step, or stop.",
  examples: [],
};

let filter_action_exps = (act: Language.FilterAction.t): group => {
  {
    id: FilterAction,
    forms: [filter_action_exp(act)],
  };
};

let filter_eval_exp = (~act_id: Id.t, ~pat_id: Id.t, ~body_id: Id.t): form => {
  let eval = exp("eval");
  let explanation =
    sprintf(
      "The stepper will [*skip-over/eval*](%s) the evaluation of any expression that matches the [*pattern*](%s) inside [*body*](%s).",
      Id.to_string(act_id),
      Id.to_string(pat_id),
      Id.to_string(body_id),
    );
  let form = [
    mk_filter([[space(), eval, mk_ap_exp([[pat]]), space()]]),
    linebreak(),
    body,
  ];
  {
    id: FilterExp((Eval, All)),
    syntactic_form: form,
    colorings: [
      (Piece.id(eval), act_id),
      (Piece.id(pat), pat_id),
      (Piece.id(body), body_id),
    ],
    expandable_id: Some((Piece.id(eval), [eval])),
    explanation,
    examples: [filter_eval_example],
  };
};

let filter_stop_exp = (~act_id: Id.t, ~pat_id: Id.t, ~body_id: Id.t): form => {
  let stop = exp("stop");
  let explanation =
    sprintf(
      "The stepper will [*stop*](%s) at any expression that matches the [*pattern*](%s) inside [*body*](%s), and will resume immediately. Debug filters override the stepper's show-steps settings (such as hiding case steps), but steps with nothing to display are always taken silently.",
      Id.to_string(act_id),
      Id.to_string(pat_id),
      Id.to_string(body_id),
    );
  let form = [
    mk_filter([[space(), stop, mk_ap_exp([[pat]]), space()]]),
    linebreak(),
    body,
  ];
  {
    id: FilterExp((Step, One)),
    syntactic_form: form,
    colorings: [
      (Piece.id(stop), act_id),
      (Piece.id(pat), pat_id),
      (Piece.id(body), body_id),
    ],
    expandable_id: Some((Piece.id(stop), [stop])),
    explanation,
    examples: [filter_stop_example],
  };
};

let filter_step_exp = (~act_id: Id.t, ~pat_id: Id.t, ~body_id: Id.t): form => {
  let step = exp("step");
  let explanation =
    sprintf(
      "The stepper will [*step-through*](%s) at any expression that matches the [*pattern*](%s) inside [*body*](%s), and will resume stepping after evaluating that expression. Debug filters override the stepper's show-steps settings (such as hiding case steps), but steps with nothing to display are always taken silently.",
      Id.to_string(act_id),
      Id.to_string(pat_id),
      Id.to_string(body_id),
    );
  let form = [
    mk_filter([[space(), step, mk_ap_exp([[pat]]), space()]]),
    linebreak(),
    body,
  ];
  {
    id: FilterExp((Step, All)),
    syntactic_form: form,
    colorings: [
      (Piece.id(step), act_id),
      (Piece.id(pat), pat_id),
      (Piece.id(body), body_id),
    ],
    expandable_id: Some((Piece.id(step), [step])),
    explanation,
    examples: [filter_step_example],
  };
};

let filter_exp =
    (
      ~act: Language.FilterAction.t,
      ~act_id: Id.t,
      ~pat_id: Id.t,
      ~body_id: Id.t,
    )
    : group => {
  let eval_form = filter_eval_exp(~act_id, ~pat_id, ~body_id);
  let hide_form = filter_hide_exp(~act_id, ~pat_id, ~body_id);
  let step_form = filter_step_exp(~act_id, ~pat_id, ~body_id);
  let stop_form = filter_stop_exp(~act_id, ~pat_id, ~body_id);
  let forms =
    switch (act) {
    | (Eval, All) => [eval_form, hide_form, step_form, stop_form]
    | (Eval, One) => [hide_form, eval_form, step_form, stop_form]
    | (Step, All) => [step_form, stop_form, eval_form, hide_form]
    | (Step, One) => [stop_form, step_form, eval_form, hide_form]
    };
  {
    id: FilterExp(act),
    forms,
  };
};

let filter_unresolved_exp = (~cond_id: Id.t, ~body_id: Id.t): group => {
  let cond = exp("act(pat)");
  let explanation =
    sprintf(
      "A debug filter controls which steps are shown in the stepper inside [*body*](%s). Write [*act(pat)*](%s) using one of the actions eval, hide, step, or stop applied to a pattern. Debug filters override the stepper's show-steps settings (such as hiding case steps), but steps with nothing to display are always taken silently.",
      Id.to_string(body_id),
      Id.to_string(cond_id),
    );
  let syntactic_form = [
    mk_filter([[space(), cond, space()]]),
    linebreak(),
    body,
  ];
  singleton({
    id: FilterUnresolved,
    syntactic_form,
    colorings: [(Piece.id(cond), cond_id), (Piece.id(body), body_id)],
    expandable_id: None,
    explanation,
    examples: [
      filter_eval_example,
      filter_hide_example,
      filter_step_example,
      filter_stop_example,
    ],
  });
};

let filter_selector_exp_example = {
  sub_id: FilterSelector(Exp),
  term: mk_example("debug eval($e) in\n1 + 2 + 3 + 4"),
  message: "Here $e matches any expression when applying the eval filter, starting with 1 + 2 as the next expression to be evaluated.",
};

let filter_selector_exp_exp: form = {
  let e = exp("$e");
  {
    id: FilterSelector(Exp),
    syntactic_form: [e],
    colorings: [],
    expandable_id: Some((Piece.id(e), [e])),
    explanation: "Matches any expression when applying filters to an expression.",
    examples: [filter_selector_exp_example],
  };
};

let filter_selector_val_example = {
  sub_id: FilterSelector(Val),
  term:
    mk_example(
      "debug eval($e) in\ndebug step($v * $v) in\n(1 + 2) * (3 + 4)",
    ),
  message: {|Here $v matches any value when applying the step filter to an expression.

For example, $v matches 3, but does not match 1 + 2 because it is an expression, not a value.

$v * $v matches 3 * 7, but does not match (1 + 2) * (3 + 4) because both the left-hand side and right-hand side of the multiplication are expressions, not values.

In this case, the two $v selectors match the values 3 and 7, so the stepper stops when the expression evaluates to 3 * 7.|},
};

let filter_selector_val_exp: form = {
  let v = exp("$v");
  {
    id: FilterSelector(Val),
    syntactic_form: [v],
    colorings: [],
    expandable_id: Some((Piece.id(v), [v])),
    explanation: "Matches any value (fully evaluated expression) when applying filters to an expression.",
    examples: [filter_selector_val_example],
  };
};

let filter_selector_exps = (sel: Language.FilterSelector.t): group => {
  switch (sel) {
  | Exp => {
      id: FilterSelector(sel),
      forms: [filter_selector_exp_exp, filter_selector_val_exp],
    }
  | Val => {
      id: FilterSelector(sel),
      forms: [filter_selector_val_exp, filter_selector_exp_exp],
    }
  };
};
