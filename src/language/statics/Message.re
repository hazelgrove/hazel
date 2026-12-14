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

/* Non-error inspector payload for expressions / patterns: syn_ty against ana.
   Default is synthesis-only (no Ana payload). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type exp =
  | Default
  | AnaDeferralConsistent(Typ.t)
  /* `m.y` where the module has no member y, or `m.T` where T is a type
     member: the dot's payload; the error is on the label. */
  | ModuleMemberNotFound(Mark.member_not_found)
  | ModuleMemberIsType(Var.t)
  /* `t.y` where the tuple has no label y: the dot's payload; the error is
     on the label. */
  | TupleLabelNotFound(LabeledTuple.label, list(LabeledTuple.label))
  /* An application whose implicit parameters were resolved: each binder
     with the instance chosen for it, plus the usual type payload. */
  | ImplicitResolved({
      resolved: list((Var.t, Var.t)),
      common: ok_common,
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
  /* `M.T` or `M.P.T` where the module has no such member: the projection's
     payload; the error is on the label. */
  | ModuleMemberMissing(TypExpectation.module_member, Mark.member_not_found)
  /* What a projection's right is when it is not a label. */
  | ProdProjectionBadLabel(Typ.t)
  /* A projection whose left names neither a module nor a tuple type: the
     left's node says why, or its type is unknown. */
  | ProdProjectionUnknownLeft(Typ.t)
  /* `S.T` where S is a signature alias and T is abstract in it. */
  | AbstractMemberOfSignature(Var.t);

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type ok_typ =
  | Variant(Constructor.t, Typ.t)
  | TypeAlias(TyVar.t, Typ.t)
  | WHNormalizedTo({
      unnormalized: Typ.t,
      whnormalized: Typ.t,
    })
  | Type(Typ.t)
  /* A module path (`M`, `M.P`) on the left of a projection, and the
     module's signature; unknown for a value of unknown type, which may be a
     module. */
  | ModulePath({
      path: Typ.t,
      signature: Typ.t,
    })
  | EmptyLabel
  /* `M.T` where T is abstract in M's signature: an opaque type. */
  | PathAbstract(Typ.t)
  | TypeUnderdetermined(underdetermined_typ);

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type ok_tpat =
  | Empty
  | Var(string);

/* Single inspector payload for all sorts (non-error branch); errors use marks. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Exp(exp)
  | Pat(pat)
  | TypOk(ok_typ)
  | TPatOk(ok_tpat);
