open ExplainThisForm;
open Example;

/* No triv_exp doc: `decide` routes Tuple([]) in expression position to the
   function/let pattern cases, and in pattern position to TerminalPat.triv, so
   an exp-side trivial-value group is unreachable. */

let deferral_exp_ex = {
  sub_id: Deferral,
  term:
    mk_example(
      "let plus = fun (x, y) -> x + y in\nlet incr = plus(_, 1) in\nincr(5)",
    ),
  message: "In the partial application plus(_, 1), the deferral expression marks the first argument, which was not applied until in the full function application incr(5).",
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

let meta_var_exp_ex = {
  sub_id: MetaVar,
  term: mk_example("pause $e in\nlet x = 1 in\nx + 2"),
  message: "The filter pause $e in pauses the stepper at every step: $e matches any expression.",
};
let meta_var_exp: form = {
  id: MetaVarExp,
  syntactic_form: [exp("$e")],
  colorings: [],
  expandable_id: None,
  explanation: "In a stepper filter's pattern, `$e` matches any expression and `$v` any value.",
  examples: [meta_var_exp_ex],
};
let meta_var_exps: group = {
  id: MetaVarExp,
  forms: [meta_var_exp],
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

let int_exp = (n: Bigint.t): form => {
  id: IntExp,
  syntactic_form: [n |> Bigint.to_string |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "A number literal.",
  examples: [],
};
let int_exps = (i: Bigint.t): group => singleton(int_exp(i));

let sint_exp = (n: int): form => {
  id: SIntExp,
  syntactic_form: [n |> string_of_int |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "A system integer literal.",
  examples: [],
};
let sint_exps = (i: int): group => singleton(sint_exp(i));

let nat_exp = (n: Bigint.t): form => {
  id: NatExp,
  syntactic_form: [n |> Bigint.to_string |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "A natural number literal.",
  examples: [],
};
let nat_exps = (i: Bigint.t): group => singleton(nat_exp(i));

let float_exp = (f: float): form => {
  id: FloatExp,
  syntactic_form: [f |> string_of_float |> exp],
  colorings: [],
  expandable_id: None,
  explanation: "A floating-point literal.",
  examples: [],
};
let float_exps = (f: float): group => singleton(float_exp(f));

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
