/* The written terms (Grammar.Syntax), specialised to IdTag annotations: one
   module per sort, each the sort's helpers (Exp.Make, Pat.Make, ...) at the
   Syntax stage, plus its injection into the Unified terms. */

module G = Grammar.Syntax;
[@deriving (show({with_path: false}), sexp, yojson)]
type tag = IdTagged.IdTag.t;

[@deriving (show({with_path: false}), sexp, yojson)]
type any = G.any_t(tag);

module Exp = {
  include Exp.Make(Stage.Syntax);
  let inject: t => TermBase.Exp.t = Grammar.Inject.convert_exp_t(Fn.id);
};
module Pat = {
  include Pat.Make(Stage.Syntax);
  let inject: t => TermBase.Pat.t = Grammar.Inject.convert_pat_t(Fn.id);
};
module Typ = {
  include Typ.Make(
            Stage.Syntax,
            {
              let proof_exp = Exp.inject;
            },
          );
  let inject: t => TermBase.Typ.t = Grammar.Inject.convert_typ_t(Fn.id);
};
module TPat = TPat.Make(Stage.Syntax);
module Mod = Mod.Make(Stage.Syntax);
module Sig = Sig.Make(Stage.Syntax);
module MPat = MPat.Make(Stage.Syntax);
module Label = Label.Make(Stage.Syntax);
module Rul = Rul.Make(Stage.Syntax);

/* A written tuple's entry (see TupleEntry) */
module TupleEntry = TupleEntry.Make(Stage.Syntax);

module Any = {
  include Any.Make(Stage.Syntax);
  let inject: t => TermBase.Any.t = Grammar.Inject.convert_any_t(Fn.id);
};
