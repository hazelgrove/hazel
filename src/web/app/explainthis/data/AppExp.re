open Haz3lcore;
open ExplainThisForm;
open Example;

let funapp_exp_ex = {
  sub_id: FunAp,
  term: mk_example("(fun x -> x)(1)"),
  message: "The identity function is applied to `1`. The argument `x` is bound to `1` in the function body and the body evaluates to `1`.",
};
// TODO Has a red box around it in the result
let conapp_exp_ex = {
  sub_id: ConAp,
  term: mk_example("type T = None + Some(Int)\nin Some(1)"),
  message: "The constructor `Some` is applied to `1`, which evaluates to `Some(1)`.",
};
let deferred_funapp_exp_ex = {
  sub_id: DeferredAp,
  term:
    mk_example(
      "let plus = fun (x, y) -> x + y in\nlet incr = plus(_, 1) in\nincr(5)",
    ),
  message: "The `plus` function is partially applied: `y` is given `1`, and `_` defers `x`. The body of `plus` does not run yet, so `incr` is a function still waiting for that argument. The full application `incr(5)` supplies `5` for `x`, and the expression evaluates to `6`.",
};
let exp_fun = exp("e_fun");
let exp_arg = exp("e_arg");
let funapp_exp_coloring_ids =
    (~x_id: Id.t, ~arg_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(exp_fun), x_id),
  (Piece.id(exp_arg), arg_id),
];
let funapp_exp_form = [exp_fun, mk_ap_exp([[exp_arg]])];
let funapp_exp = (~x_id: Id.t, ~arg_id: Id.t): form => {
  id: FunApExp,
  syntactic_form: funapp_exp_form,
  colorings: funapp_exp_coloring_ids(~x_id, ~arg_id),
  expandable_id: None,
  explanation:
    sprintf(
      "Applies the [*function*](%s) to the [*argument*](%s).",
      Id.to_string(x_id),
      Id.to_string(arg_id),
    ),
  examples: [funapp_exp_ex],
};
let exp_con = exp("e_con");
let exp_arg = exp("e_arg");
let conapp_exp_coloring_ids =
    (~x_id: Id.t, ~arg_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(exp_con), x_id),
  (Piece.id(exp_arg), arg_id),
];
let conapp_exp_form = [exp_con, mk_ap_exp([[exp_arg]])];
let conapp_exp = (~name: string, ~x_id: Id.t, ~arg_id: Id.t): form => {
  id: ConApExp,
  syntactic_form: conapp_exp_form,
  colorings: conapp_exp_coloring_ids(~x_id, ~arg_id),
  expandable_id: None,
  explanation:
    sprintf(
      "Applies the [*`%s` constructor*](%s) to the [*argument*](%s).",
      name,
      Id.to_string(x_id),
      Id.to_string(arg_id),
    ),
  examples: [conapp_exp_ex],
};
let exp_fun = exp("e_fun");
/* One placeholder and link for each actual argument, including each
   underscore. A link to a whole class of arguments has no tile to jump to. */
let deferred_funapp_exp = (~x_id: Id.t, ~slots: list((Id.t, bool))): form => {
  let pieces =
    List.mapi(slots, ~f=(i, (_, deferred)) =>
      deferred ? deferral() : exp(sprintf("e%d", i + 1))
    );
  let args =
    List.concat_mapi(pieces, ~f=(i, p) =>
      i == 0 ? [p] : [comma_exp(), space(), p]
    );
  let arguments =
    List.mapi(slots, ~f=(i, (id, deferred)) =>
      (sprintf("argument %d", i + 1), id, deferred)
    );
  let (later, now) =
    List.partition_tf(arguments, ~f=((_, _, deferred)) => deferred);
  let link = args =>
    named_links(List.map(args, ~f=((name, id, _)) => (name, id)));
  let fn = sprintf("[*function*](%s)", Id.to_string(x_id));
  {
    id: DeferredApExp,
    syntactic_form: [exp_fun, mk_ap_exp([args])],
    colorings: [
      (Piece.id(exp_fun), x_id),
      ...zip_colorings(pieces, List.map(slots, ~f=fst)),
    ],
    expandable_id: None,
    explanation:
      List.is_empty(now)
        ? sprintf("Defers %s of the %s.", link(later), fn)
        : sprintf(
            "Applies the %s to %s, leaving %s for a later call.",
            fn,
            link(now),
            link(later),
          ),
    examples: [deferred_funapp_exp_ex],
  };
};

let funaps = (~x_id: Id.t, ~arg_id: Id.t): group =>
  singleton(funapp_exp(~x_id, ~arg_id));

let conaps = (~name: string, ~x_id: Id.t, ~arg_id: Id.t): group =>
  singleton(conapp_exp(~name, ~x_id, ~arg_id));

let deferredaps = (~x_id: Id.t, ~slots: list((Id.t, bool))): group =>
  singleton(deferred_funapp_exp(~x_id, ~slots));

let livelitapp_exp_ex = {
  sub_id: LivelitAp,
  term: mk_example("^slider(50)"),
  message: "The `slider` livelit is expanded to its value, which is `50` in this case. The livelit presents a GUI widget that allows setting the value.",
};

let exp_livelit = exp("^livelit_name");
let exp_arg = exp("model");
let livelitapp_exp_coloring_ids =
    (~x_id: Id.t, ~arg_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(exp_livelit), x_id),
  (Piece.id(exp_arg), arg_id),
];

let livelitapp_exp = (~x_id: Id.t, ~arg_id: Id.t): form => {
  id: LivelitApExp,
  syntactic_form: [exp_livelit, mk_ap_exp([[exp_arg]])],
  colorings: livelitapp_exp_coloring_ids(~x_id, ~arg_id),
  expandable_id: None,
  explanation:
    sprintf(
      "Expands the [*livelit*](%s) to some value based on its [*model*](%s). When projected, creates a GUI widget.",
      Id.to_string(x_id),
      Id.to_string(arg_id),
    ),
  examples: [livelitapp_exp_ex],
};

let livelitaps = (~x_id: Id.t, ~arg_id: Id.t): group =>
  singleton(livelitapp_exp(~x_id, ~arg_id));
