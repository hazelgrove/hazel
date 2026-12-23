open Util;

/* Static messages: the inspector's payloads for unmarked nodes. Marks on Info
   are authoritative for errors (no marks ⇒ no error). */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_ana =
  | Consistent({
      ana: Typ.t,
      syn: Typ.t,
      meet: Typ.t,
    })
  /* Unmarked here: the inconsistency is marked further down, where it
     arose. */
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

/* Non-error inspector payload for expressions / patterns: syn_ty against ana.
   Default is synthesis-only (no Ana payload). */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type exp =
  | Default
  | AnaDeferralConsistent(Typ.t)
  /* `M.y` where the module has no member y: the dot's payload; the error is
     on the label. */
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
  /* `M.T` where T is abstract in M's signature: an opaque type. */
  | PathAbstract(Typ.t)
  | TypeUnderdetermined(underdetermined_typ);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_tpat =
  | Empty
  | Var(string)
  /* A type alias's name, and its definition as written: the cursor
     inspector's full view shows both (#2674). */
  | Alias(string, Typ.t);

/* Single inspector payload for all sorts (non-error branch); errors use marks. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Exp(exp)
  | Pat(pat)
  | TypOk(ok_typ)
  | TPatOk(ok_tpat);
