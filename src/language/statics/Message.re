open Util;

/* Static messages: the inspector's payloads for unmarked nodes. Marks on Info
   are authoritative for errors (no marks ⇒ no error). */

/* A piece of a message in which more than text is shown, for errors too, so that
   the inspector and the messages as text say the same: ErrorPrint joins the
   pieces, and CursorInspector shows each in its own way. */
type part =
  | Text(string)
  | Label(LabeledTuple.label)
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
  | ProdProjectionBadArgs({
      product: option(Typ.t),
      label: option(Label.t),
    });

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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
  | Default /* show just the class label, no extra message body */
  | TypeUnderdetermined(underdetermined_typ);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ok_tpat =
  | Empty
  | Default /* show just the class label, no extra message body */
  | TypeAlias({
      name: string,
      kind: TypKind.t,
      definition: option(Typ.t),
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
