open Util;

/* Static messages: the inspector's payloads for unmarked nodes. Marks on Info
   are authoritative for errors (no marks ⇒ no error). */

/* A piece of a message in which more than text is shown, for errors too, so that
   the inspector and the messages as text say the same: ErrorPrint joins the
   pieces, and CursorInspector shows each in its own way. */
type part =
  | Text(string)
  | Label(LabeledTuple.label)
  | Member(Var.t)
  /* An expression, as `id@<Int>`. */
  | Code(string)
  /* A type, in the ctx of the message, shown as any other there. */
  | Typ(Typ.t);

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
  /* `m.y` where the module has no member y, or `m.T` where T is a type
     member: the dot's payload; the error is on the label. */
  | ModuleMemberNotFound(Mark.member_not_found)
  | ModuleMemberIsType(Var.t)
  | Common(ok_common);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type pat =
  | Default
  | Common(ok_common);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type underdetermined_typ =
  | EntryDependsOnItself(Typ.t)
  | ProdExtensionUnderdetermined(list(Typ.t))
  | ProdProjectionMissingLabel(LabeledTuple.label, list(LabeledTuple.label))
  /* What a projection's right is when it is not a name. */
  | ProdProjectionBadLabel(Label.t)
  /* `M.T` or `M.P.T` where the module has no such member: the projection's
     payload; the error is on the label. */
  | ModuleMemberMissing(TypExpectation.module_member, Mark.member_not_found)
  /* A projection whose left names neither a module nor a tuple type: the
     left's node says why, or its type is unknown. */
  | ProdProjectionUnknownLeft(Typ.t);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_typ =
  | Variant(Constructor.t, Typ.t)
  | TypeAlias(TyVar.t, Typ.t)
  | WHNormalizedTo({
      unnormalized: Typ.t,
      /* Made when it is shown: it can be long, and is said at each use. */
      whnormalized: lazy_t(Typ.t),
    })
  | Kind(TypKind.t)
  | Type(Typ.t)
  /* a type function (arrow kind), where one is allowed */
  | TypeFunction(Typ.t, TypKind.t)
  /* A module path (`M`, `M.P`) on the left of a projection, and the
     module's signature; unknown for a value of unknown type, which may be a
     module. */
  | ModulePath({
      path: Typ.t,
      signature: Typ.t,
    })
  | Default /* show just the class label, no extra message body */
  | TypeUnderdetermined(underdetermined_typ);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Exp(exp)
  | Pat(pat)
  | TypOk(ok_typ)
  | TPatOk(ok_tpat);
