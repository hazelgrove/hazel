/* A named type declaration, as written and by binding site. */
type item =
  pri {
    tp: TPat.t,
    head: TPat.t,
    params: list(TPat.t),
    def: TermBase.Typ.t,
    written: TyVar.t,
    name: TyVar.t,
  };

type scope = Ctx.TyVarMap.t(item);
type definitions = list((TPat.t, TermBase.Typ.t));
let of_pair: ((TPat.t, TermBase.Typ.t)) => option(item);
let of_signature: list(Sig.t) => definitions;
let of_module: list(TermBase.Mod.t) => definitions;
let heads: (Ctx.t, definitions) => (list(item), scope);
let add: (scope, item) => scope;
let dependencies: (scope, item) => list(item);
let entry: (~kind: Ctx.kind=?, ~typ_kind: TypKind.t=?, item) => Ctx.tvar_entry;
let in_def: (~by_site: bool, Ctx.t, scope, TPat.t, TermBase.Typ.t) => Ctx.t;
