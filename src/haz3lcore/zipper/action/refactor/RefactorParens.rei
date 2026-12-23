/* Whether a term spliced in at a position needs parentheses. */
let splice_parens_needed:
  (~program: Language.Exp.t, ~at: Id.t, Language.Exp.t) => bool;
/* Not used anywhere at present */
let reparses_region: Language.Exp.t => bool;
