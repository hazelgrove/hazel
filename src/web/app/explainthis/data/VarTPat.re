open ExplainThisForm;
open Example;

let var_typ_pat = (~is_variable: bool, n: string): form => {
  id: VarTPat,
  syntactic_form: [n |> abbreviate |> tpat],
  colorings: [],
  expandable_id: None,
  explanation:
    is_variable
      ? sprintf("`%s` binds a type variable.", n)
      : sprintf("`%s` names a type.", n),
  examples: [],
};

let var_typ_pats = (~is_variable: bool, n: string): group =>
  singleton(var_typ_pat(~is_variable, n));
