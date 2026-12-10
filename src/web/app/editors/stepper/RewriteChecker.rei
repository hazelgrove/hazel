let name_other: (unit, Language.Exp.t) => string;
let print_exp_for_algebrite:
  (~name_other: Language.Exp.t => string, Language.Exp.t) => string;
let checkEquality: (string, string) => bool;
let check_rewrite: (Language.Exp.t, Language.Exp.t) => bool;
