/* The written terms (Grammar.Syntax), specialised to IdTag annotations: one
   module per sort, each the sort's helpers (Exp.Make, Pat.Make, ...) at the
   Syntax stage, plus its injection into the Unified terms. */

module G = Grammar.Syntax;
[@deriving (show({with_path: false}), sexp, yojson)]
type tag = IdTagged.IdTag.t;

[@deriving (show({with_path: false}), sexp, yojson)]
type any = G.any_t(tag);

/* Written terms are equal when they are the same but for their ids */
let ids_aside = (_: tag, _: tag) => true;

module Exp = {
  include Exp.Make(Stage.Syntax);
  let inject: t => TermBase.Exp.t = Grammar.Inject.convert_exp_t(Fn.id);
  let equal = G.equal_exp_t(ids_aside);
};
module Pat = {
  include Pat.Make(Stage.Syntax);
  let inject: t => TermBase.Pat.t = Grammar.Inject.convert_pat_t(Fn.id);
  let equal = G.equal_pat_t(ids_aside);
};
module Typ = {
  include Typ.Make(
            Stage.Syntax,
            {
              /* A proof type's proposition is an elaborated expression,
                 never a value only evaluation makes, so it reads back */
              let proof_of_exp = e =>
                Readback.exp(e) |> Option.value_exn(~message="proof type");
            },
          );
  let inject: t => TermBase.Typ.t = Grammar.Inject.convert_typ_t(Fn.id);
  let equal = G.equal_typ_t(ids_aside);
};
module TPat = {
  include TPat.Make(Stage.Syntax);
  let inject: t => TermBase.TPat.t = Grammar.Inject.convert_tpat_t(Fn.id);
};
module Mod = Mod.Make(Stage.Syntax);
module Sig = Sig.Make(Stage.Syntax);
module MPat = MPat.Make(Stage.Syntax);
module Label = {
  include Label.Make(Stage.Syntax);
  let inject: t => TermBase.Label.t = Grammar.Inject.convert_label_t(Fn.id);
  let equal = G.equal_label_t(ids_aside);
};
module Rul = Rul.Make(Stage.Syntax);

/* A written tuple's entry (see TupleEntry) */
module TupleEntry = {
  include TupleEntry.Make(Stage.Syntax);
  /* The entry, its label injected and its value through [f] */
  let inject = (f: 'e1 => 'e2, entry: t('e1)): TupleEntry.t('e2) =>
    Grammar.Inject.convert_tuple_entry(Fn.id, f, entry);
};

module Any = {
  include Any.Make(Stage.Syntax);
  let inject: t => TermBase.Any.t = Grammar.Inject.convert_any_t(Fn.id);
  let equal = G.equal_any_t(ids_aside);
};

/* Written terms with fresh ids, for code a tool writes */
module Fresh =
  Grammar.SyntaxFactory({
    type t = tag;
    let default_value = IdTagged.IdTag.fresh;
  });
