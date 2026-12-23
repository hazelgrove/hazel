[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_ana =
  | Consistent({
      ana: Typ.t,
      syn: Typ.t,
      meet: Typ.t,
    })
  | Inconsistent({
      ana: Typ.t,
      syn: Typ.t,
    })
  | InternallyInconsistent({
      ana: Typ.t,
      nomeet: list(Typ.t),
    });
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_common =
  | Syn(Typ.t)
  | Ana(ok_ana);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type exp =
  | Default
  | AnaDeferralConsistent(Typ.t)
  | ModuleMemberNotFound({
      name: Var.t,
      members: list(Var.t),
    })
  | Common(ok_common);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type pat =
  | Default
  | Common(ok_common);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type underdetermined_typ =
  | ProdExtensionUnderdetermined(list(Typ.t))
  | ProdProjectionMissingLabel(LabeledTuple.label, list(LabeledTuple.label))
  | ModuleTypeMemberMissing(Var.t, list(Var.t))
  | AbstractMemberOfSignature(Var.t)
  | ProdProjectionBadArgs({
      product: option(Typ.t),
      label: option(Typ.t),
    });
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_typ =
  | Variant(Constructor.t, Typ.t)
  | TypeAlias(TyVar.t, Typ.t)
  | WHNormalizedTo({
      unnormalized: Typ.t,
      whnormalized: Typ.t,
    })
  | Type(Typ.t)
  | EmptyLabel
  | PathAbstract(Typ.t)
  | TypeUnderdetermined(underdetermined_typ);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_tpat =
  | Empty
  | Var(string)
  | Alias(string, Typ.t);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Exp(exp)
  | Pat(pat)
  | TypOk(ok_typ)
  | TPatOk(ok_tpat);
