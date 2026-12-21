open Util;

/* Static messages: the inspector's payloads for unmarked nodes. Marks on Info
   are authoritative for errors (no marks ⇒ no error). */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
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

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type ok_common =
  | Syn(Typ.t)
  | Ana(ok_ana);

/* What implicit type application found for one binder of a call's callee
   (see Instantiation). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type type_argument =
  | Solved(Typ.t)
  /* Nothing in the call says what it is: it is `?`. */
  | Undetermined
  /* The call uses it at types that do not meet: it is `?`. */
  | Conflict(list(Typ.t));

/* Non-error inspector payload for expressions / patterns: syn_ty against ana.
   Default is synthesis-only (no Ana payload). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type exp =
  | Default
  | AnaDeferralConsistent(Typ.t)
  /* The callee of a call that writes no type arguments: its `poly` type,
     and what was found for each binder, by name. */
  | Instance({
      poly: Typ.t,
      args: list((string, type_argument)),
    })
  | Common(ok_common);

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type pat =
  | Default
  | Common(ok_common);

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type underdetermined_typ =
  | ProdExtensionUnderdetermined(list(Typ.t))
  | ProdProjectionMissingLabel(LabeledTuple.label, list(LabeledTuple.label))
  | ProdProjectionBadArgs({
      product: option(Typ.t),
      label: option(Typ.t),
    });

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type ok_typ =
  | Variant(Constructor.t, Typ.t)
  | TypeAlias(TyVar.t, Typ.t)
  | WHNormalizedTo({
      unnormalized: Typ.t,
      whnormalized: Typ.t,
    })
  | Kind(TypKind.t)
  | Type(Typ.t)
  /* a type function (arrow kind), where one is allowed */
  | TypeFunction(Typ.t, TypKind.t)
  | EmptyLabel
  | Default /* show just the class label, no extra message body */
  | TypeUnderdetermined(underdetermined_typ);

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type ok_tpat =
  | Empty
  | Default /* show just the class label, no extra message body */
  | TypeAlias({
      name: string,
      kind: TypKind.t,
    })
  | TypeParameter({
      name: string,
      kind: TypKind.t,
    });

/* Single inspector payload for all sorts (non-error branch); errors use marks. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Exp(exp)
  | Pat(pat)
  | TypOk(ok_typ)
  | TPatOk(ok_tpat);
