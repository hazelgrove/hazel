/* Type-directed suggestions for TyDi, filtered to the forms that fit the type
   the cursor's position expects. One function per syntactic slot, since an
   operator, an operand and a leading form admit different candidates at the
   same `Info.t`. */

let suggest_operator:
  (~prefix: string=?, Language.Info.t) => list(TyDiSuggestion.t);

let suggest_operand:
  (~prefix: string=?, Language.Info.t) => list(TyDiSuggestion.t);

let suggest_leading:
  (~prefix: string=?, Language.Info.t) => list(TyDiSuggestion.t);

/* The delimiter sets and the tables derived from them. Exported for
   Test_TyDi. */
module Delims: {
  let leading: Language.Sort.t => list(string);
  let infix: Language.Sort.t => list(string);
  let const_mono: Language.Sort.t => list(string);
};

module Typ: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type tables = {
    leading: list((Language.Token.t, Language.Typ.t)),
    operands: list((Language.Token.t, Language.Typ.t)),
    operators: list((Language.Token.t, Language.Typ.t)),
  };
  let tables: unit => tables;
  let install: tables => unit;
  let deliberately_untyped: list(Language.Token.t);
  let of_const_mono_delim: Lazy.t(list((Language.Token.t, Language.Typ.t)));
  let of_infix_delim: Lazy.t(list((Language.Token.t, Language.Typ.t)));
  let of_leading_delim: Lazy.t(list((Language.Token.t, Language.Typ.t)));
};
