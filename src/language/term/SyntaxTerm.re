/* The written terms (Grammar.Syntax), specialised to IdTag annotations: one
   module per sort, each the sort's helpers (Exp.Make, Pat.Make, ...) at the
   Syntax stage, with an equality that sets ids aside. A written term becomes
   an internal one only by statics' elaboration. */

module G = Grammar.Syntax;
[@deriving (show({with_path: false}), sexp, yojson)]
type tag = IdTagged.IdTag.t;

[@deriving (show({with_path: false}), sexp, yojson)]
type any = G.any_t(tag);

/* Written terms are equal when they are the same but for their ids */
let ids_aside = (_: tag, _: tag) => true;

module Exp = {
  include Exp.Make(Stage.Syntax);
  let equal = G.equal_exp_t(ids_aside);
};
module Pat = {
  include Pat.Make(Stage.Syntax);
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
  let equal = G.equal_typ_t(ids_aside);
};
module TPat = TPat.Make(Stage.Syntax);
module Mod = Mod.Make(Stage.Syntax);
module Sig = Sig.Make(Stage.Syntax);
module MPat = MPat.Make(Stage.Syntax);
module Label = {
  include Label.Make(Stage.Syntax);
  let equal = G.equal_label_t(ids_aside);
};
module Rul = Rul.Make(Stage.Syntax);

/* A written tuple's entry (see TupleEntry) */
module TupleEntry = TupleEntry.Make(Stage.Syntax);

module Any = {
  include Any.Make(Stage.Syntax);
  let equal = G.equal_any_t(ids_aside);
};

/* Written terms with fresh ids, for code a tool writes */
module Fresh =
  Grammar.SyntaxFactory({
    type t = tag;
    let default_value = IdTagged.IdTag.fresh;
  });
