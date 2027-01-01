open ExplainThisForm;
open Example;

let triv_exp: form = {
  id: TrivExp,
  syntactic_form: [exp("()")],
  colorings: [],
  expandable_id: None,
  explanation: "The unique value of type `()`.",
  examples: [],
};
let triv_exps: group = singleton(triv_exp);

let deferral_exp_ex = {
  sub_id: Deferral,
  term:
    mk_example(
      "let plus = fun (x, y) -> x + y in\nlet incr = plus(_, 1) in\nincr(5)",
    ),
  message: "In the partial application `plus(_, 1)`, the deferral expression marks the first argument, which was not applied until the full function application `incr(5)`.",
};
let deferral_exp: form = {
  id: DeferralExp,
  syntactic_form: [exp("_")],
  colorings: [],
  expandable_id: None,
  explanation: "Marks an argument that has not yet been applied in a partial application.",
  examples: [deferral_exp_ex],
};
let deferral_exps: group = {
  id: DeferralExp,
  forms: [deferral_exp],
};

let bool_exp = (b: bool): form => {
  id: BoolExp,
  syntactic_form: [exp(b |> string_of_bool)],
  colorings: [],
  expandable_id: None,
  explanation: "A boolean literal, either `true` or `false`.",
  examples: [],
};
let bool_exps = (b: bool): group => singleton(bool_exp(b));

/* Two literals can share a shortened heading. Name the full value here. */
let number_exp = (id: form_id, kind, n: string): group =>
  singleton({
    id,
    syntactic_form: [number(Exp, n)],
    colorings: [],
    expandable_id: None,
    explanation: sprintf("`%s` is a %s literal.", n, kind),
    examples: [],
  });

let int_exps = number_exp(IntExp, "number");
let sint_exps = number_exp(SIntExp, "system integer");
let nat_exps = number_exp(NatExp, "natural number");
let float_exps = number_exp(FloatExp, "floating-point");

let string_exp = (s: string): form => {
  id: StringExp,
  syntactic_form: [s |> abbreviate |> Haz3lcore.Token.string_quote |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "A string literal. Any character besides double quotes (`\"`) can be used.",
  examples: [],
};
let string_exps = (s: string): group => singleton(string_exp(s));

let var_exp = (n: string): form => {
  id: VarExp,
  syntactic_form: [n |> abbreviate |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "Takes the value of the expression that it was bound to.",
  examples: [],
};
let var_exps = (x: string): group => singleton(var_exp(x));

let livelit_name_exp = (n: string): form => {
  id: LivelitName,
  syntactic_form: ["^" ++ n |> abbreviate |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "Expands to some value, and when projected, creates an interactable GUI widget.",
  examples: [],
};
let livelit_name_exps = (x: string): group =>
  singleton(livelit_name_exp(x));

let ctr_exp = (c: string): form => {
  id: CtrExp,
  syntactic_form: [c |> abbreviate |> exp],
  colorings: [],
  expandable_id: None,
  explanation: sprintf("`%s` is a constructor for a sum type variant.", c),
  examples: [],
};
let ctr = (c: string): group => singleton(ctr_exp(c));
