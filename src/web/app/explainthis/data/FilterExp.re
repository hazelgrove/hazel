open Haz3lcore;
open ExplainThisForm;
open Example;

let filter_hide_example = {
  sub_id: Filter((Eval, One)),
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
  sub_id: Filter((Eval, All)),
  term: mk_example("debug eval(1 + 2) in\n(1 + 2) + (3 + 4)"),
  message: "Here eval means any expression matching the pattern 1 + 2 is evaluated to completion silently, while the rest of the program (like 3 + 4) still steps normally. Using the pattern $e would instead evaluate the whole program silently.",
};

let filter_stop_example = {
  sub_id: Filter((Step, One)),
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
  message: "Here stop pauses the stepper at any expression matching the pattern, then resumes the surrounding filter behavior after this one step.",
};

let filter_step_example = {
  sub_id: Filter((Step, All)),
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

let filter_exp =
    (
      ~act: Language.FilterAction.t,
      ~act_id: Id.t,
      ~pat_id: Id.t,
      ~body_id: Id.t,
    )
    : group => {
  let form = (action: Language.FilterAction.t): form => {
    let head = exp(Language.FilterAction.string_of_t(action));
    let explain = message =>
      sprintf(
        message,
        Id.to_string(act_id),
        Id.to_string(pat_id),
        Id.to_string(body_id),
      );
    let (explanation, example) =
      switch (action) {
      | (Eval, One) => (
          explain(
            "The stepper will [*skip-over/hide*](%s) the first step of evaluation of any expression that matches the [*pattern*](%s) inside [*body*](%s).",
          ),
          filter_hide_example,
        )
      | (Eval, All) => (
          explain(
            "The stepper will [*skip-over/eval*](%s) the evaluation of any expression that matches the [*pattern*](%s) inside [*body*](%s).",
          ),
          filter_eval_example,
        )
      | (Step, One) => (
          explain(
            "The stepper will [*stop*](%s) at any expression that matches the [*pattern*](%s) inside [*body*](%s), and will resume immediately.",
          ),
          filter_stop_example,
        )
      | (Step, All) => (
          explain(
            "The stepper will [*step-through*](%s) at any expression that matches the [*pattern*](%s) inside [*body*](%s), and will resume stepping after evaluating that expression.",
          ),
          filter_step_example,
        )
      };
    {
      id: FilterExp(action),
      syntactic_form: [
        mk_filter([[space(), head, mk_ap_exp([[pat]]), space()]]),
        linebreak(),
        body,
      ],
      colorings: [
        (Piece.id(head), act_id),
        (Piece.id(pat), pat_id),
        (Piece.id(body), body_id),
      ],
      expandable_id: Some((Piece.id(head), [head])),
      explanation,
      examples: [example],
    };
  };
  let hide_form = form((Eval, One));
  let eval_form = form((Eval, All));
  let stop_form = form((Step, One));
  let step_form = form((Step, All));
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
      "A debug filter controls which steps are shown in the stepper inside [*body*](%s). Write [*act(pat)*](%s) using one of the actions eval, hide, step, or stop applied to a pattern.",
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

let wildcard_exp_example = {
  sub_id: Wildcard(AnyExp),
  term: mk_example("debug eval($e) in\n1 + 2 + 3 + 4"),
  message: "Here $e matches any expression when applying the eval filter, starting with 1 + 2 as the next expression to be evaluated.",
};

let wildcard_exp_exp: form = {
  let e = exp(Language.Wildcard.token(AnyExp));
  {
    id: Wildcard(AnyExp),
    syntactic_form: [e],
    colorings: [],
    expandable_id: Some((Piece.id(e), [e])),
    explanation: "Matches any expression when applying filters to an expression.",
    examples: [wildcard_exp_example],
  };
};

let wildcard_val_example = {
  sub_id: Wildcard(AnyValue),
  term:
    mk_example(
      "debug eval($e) in\ndebug step($v * $v) in\n(1 + 2) * (3 + 4)",
    ),
  message: {|Here $v matches any value when applying the step filter to an expression.

For example, $v matches 3, but does not match 1 + 2 because it is an expression, not a value.

$v * $v matches 3 * 7, but does not match (1 + 2) * (3 + 4) because both the left-hand side and right-hand side of the multiplication are expressions, not values.

In this case, the two $v selectors match the values 3 and 7, so the stepper stops when the expression evaluates to 3 * 7.|},
};

let wildcard_val_exp: form = {
  let v = exp(Language.Wildcard.token(AnyValue));
  {
    id: Wildcard(AnyValue),
    syntactic_form: [v],
    colorings: [],
    expandable_id: Some((Piece.id(v), [v])),
    explanation: "Matches any value (fully evaluated expression) when applying filters to an expression.",
    examples: [wildcard_val_example],
  };
};

let wildcard_exps = (sel: Language.Wildcard.t): group => {
  switch (sel) {
  | AnyExp => {
      id: Wildcard(sel),
      forms: [wildcard_exp_exp, wildcard_val_exp],
    }
  | AnyValue => {
      id: Wildcard(sel),
      forms: [wildcard_val_exp, wildcard_exp_exp],
    }
  };
};
