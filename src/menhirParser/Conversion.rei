/* Conversion between the Menhir parser AST and Hazel's bool-annotated
   grammar terms. */

module Exp: {
  let of_menhir_ast: AST.exp => Language.Grammar.exp_t(bool);
  let of_core: Language.Grammar.exp_t(bool) => AST.exp;
  let get_indicated_ids:
    Language.Grammar.exp_t(bool) => (Language.Exp.t, list(Language.Id.t));
};

module Typ: {
  let of_menhir_ast: AST.typ => Language.Grammar.typ_t(bool);
  let of_core: Language.Grammar.typ_t(bool) => AST.typ;
};

module MPat: {
  let of_core: Language.Grammar.mpat_t(bool) => AST.mpat;
};
