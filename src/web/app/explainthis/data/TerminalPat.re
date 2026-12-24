open Example;
open ExplainThisForm;
let wild_pat: form = {
  let explanation = "The *wildcard pattern* matches any expression.";
  {
    id: WildPat,
    syntactic_form: [pat("_")],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};

let sintlit_pat = (~lexeme=?, i: int): form => {
  let literal = number_literal(~lexeme?, SInt(i));
  {
    id: SIntPat,
    syntactic_form: [literal |> pat],
    colorings: [],
    expandable_id: None,
    explanation:
      sprintf(
        "Only expressions with value `%s` match the *`%s` pattern*.",
        literal,
        literal,
      ),
    examples: [],
  };
};

let intlit_pat = (~lexeme=?, i: Bigint.t): form => {
  let literal = number_literal(~lexeme?, Int(i));
  {
    id: IntPat,
    syntactic_form: [literal |> pat],
    colorings: [],
    expandable_id: None,
    explanation:
      sprintf(
        "Only expressions with value `%s` match the *`%s` pattern*.",
        literal,
        literal,
      ),
    examples: [],
  };
};

let floatlit_pat = (~lexeme=?, f: float): form => {
  let literal = number_literal(~lexeme?, Float(f));
  {
    id: FloatPat,
    syntactic_form: [literal |> pat],
    colorings: [],
    expandable_id: None,
    explanation:
      sprintf(
        "Only expressions with value `%s` match the *`%s` pattern*.",
        literal,
        literal,
      ),
    examples: [],
  };
};

let boollit_pat = (b: bool): form => {
  id: BoolPat,
  syntactic_form: [b |> string_of_bool |> abbreviate |> pat],
  colorings: [],
  expandable_id: None,
  explanation:
    sprintf(
      "Only expressions with value `%b` match the *`%b` pattern*.",
      b,
      b,
    ),
  examples: [],
};

let strlit_pat = (s: string): form => {
  id: StrPat,
  syntactic_form: [s |> abbreviate |> Haz3lcore.Token.string_quote |> pat],
  colorings: [],
  expandable_id: None,
  explanation:
    sprintf(
      "Only expressions with value `%s` match the *`%s` pattern*.",
      s,
      s,
    ),
  examples: [],
};

let triv_pat: form = {
  let explanation = "Only expressions with the trivial value `()` match the *trivial pattern `()`*.";
  {
    id: TrivPat,
    syntactic_form: [pat("()")],
    colorings: [],
    expandable_id: None,
    explanation,
    examples: [],
  };
};

let var_pat = (name: string): form => {
  id: VarPat,
  syntactic_form: [name |> abbreviate |> pat],
  colorings: [],
  expandable_id: None,
  explanation:
    sprintf(
      "This *pattern variable* matches any expression, binding its value to variable `%s`.",
      name,
    ),
  examples: [],
};

let ctr_pat = (name: string): form => {
  id: CtrPat,
  syntactic_form: [name |> abbreviate |> pat],
  colorings: [],
  expandable_id: None,
  explanation:
    sprintf(
      "Only expressions that match the *`%s` constructor* match this constructor pattern.",
      name,
    ),
  examples: [],
};

let wild: group = {
  id: WildPat,
  forms: [wild_pat],
};

let intlit = (~lexeme=?, i: Bigint.t): group =>
  singleton(intlit_pat(~lexeme?, i));
let sintlit = (~lexeme=?, i: int): group =>
  singleton(sintlit_pat(~lexeme?, i));

let floatlit = (~lexeme=?, f: float): group =>
  singleton(floatlit_pat(~lexeme?, f));

let boollit = (b: bool): group => singleton(boollit_pat(b));

let strlit = (s: string): group => singleton(strlit_pat(s));

let triv: group = {
  id: TrivPat,
  forms: [triv_pat],
};

let var = (name: string): group => singleton(var_pat(name));

let ctr = (name: string): group => singleton(ctr_pat(name));
