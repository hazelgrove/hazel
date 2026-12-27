/* Conversion between the Menhir parser AST and Hazel's bool-annotated
   grammar terms. */

/* Builders for the bool-annotated terms; the flag marks indicated terms */
module IndicatedG: (module type of
  Language.Grammar.Factory({
    type t = bool;
    let default_value = () => false;
  }));

module Exp: {
  let of_menhir_ast: AST.exp => Language.Grammar.exp_t(bool);
  let of_core: Language.Grammar.exp_t(bool) => AST.exp;
  let get_indicated_ids:
    Language.Grammar.exp_t(bool) => (Language.Exp.t, list(Language.Id.t));
};

module Pat: {
  let of_menhir_ast: AST.pat => Language.Grammar.pat_t(bool);
  let of_core: Language.Grammar.pat_t(bool) => AST.pat;
};

module Typ: {
  let of_menhir_ast: AST.typ => Language.Grammar.typ_t(bool);
  let of_core: Language.Grammar.typ_t(bool) => AST.typ;
};

module MPat: {
  let of_core: Language.Grammar.mpat_t(bool) => AST.mpat;
};
