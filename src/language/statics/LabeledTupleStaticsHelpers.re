/* Labeled tuple statics shared by the Exp and Pat tuple cases. */

module Map = StaticsBase.Map;
module Info = StaticsBase.Info;

/* A tuple entry's label: the errors on it, and the label its entry has
   in the tuple's type, as written. That keeps an explicit `_`: an entry
   without a label may take one from what it meets (TupleEntry.line_up), and
   one written with `_` may not. A label the analyzed type lacks is marked
   here; the tuple's own marks say what that does to its shape. A malformed
   label is an unknown label in the type. */
let check_label =
    (
      ~expected_labels: option(list(string)),
      ~duplicate_labels: list(string),
      l: Label.t,
    )
    : (list(Mark.t), Label.t) =>
  switch (l.term) {
  | Label(name) =>
    switch (expected_labels) {
    | Some(expected) when !List.mem(expected, name, ~equal=String.equal) => (
        [Mark.InvalidLabel(name, expected)],
        Label.temp(Label(name)),
      )
    | _ =>
      let marks =
        List.mem(duplicate_labels, name, ~equal=String.equal)
          ? [Mark.DuplicateLabel(name, Label(name) |> Typ.temp)] : [];
      (marks, Label.temp(Label(name)));
    }
  | ExplicitNonlabel => ([], Label.temp(ExplicitNonlabel))
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => ([], Label.temp(EmptyHole))
  };

/* Whether the product entry [t] is open: an unknown one, or one with an
   unknown label (not an explicitly unlabeled one), which may take any label */
let is_open_entry = (t: TupleEntry.t(Typ.t)): bool =>
  switch (Typ.match_tup_optional_label(t)) {
  | Some((None, _)) => true
  | Some((Some(_), _))
  | None => false
  };

/* Whether the product entry [t] has a label hole: it is open (see
   is_open_entry) for its label, not just for being unknown */
let has_label_hole = (t: TupleEntry.t(Typ.t)): bool =>
  switch (t) {
  | Labeled(_) => is_open_entry(t)
  | Unlabeled(_) => false
  };

/* The known labels of the product [ana], if it is one, and how many of
   its entries are open (see is_open_entry) */
let product_labels = (ctx: Ctx.t, ana: Typ.t): option((list(string), int)) =>
  switch (MatchedTyp.head(ctx, ana).term) {
  | Prod(ts) =>
    let names =
      List.filter_map(
        ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
        ts,
      );
    let open_entries = List.count(ts, ~f=is_open_entry);
    Some((names, open_entries));
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };

/* The known labels of the product [ana], if it is one */
let labels_of_ana = (ctx: Ctx.t, ana: Typ.t): option(list(string)) =>
  product_labels(ctx, ana) |> Option.map(~f=fst);

/* The labels a tuple with the written [labels], analyzed against [ana],
   may have, if they are known. An open entry of [ana] may take a label
   [ana] lacks: while the tuple has no more such labels than [ana] has open
   entries, this is None and the tuple's type says whether they fit. None
   too when [ana] is not a product. */
let expected_labels_of_ana =
    (ctx: Ctx.t, ana: Typ.t, ~labels: list(string)): option(list(string)) =>
  switch (product_labels(ctx, ana)) {
  | Some((names, open_entries)) =>
    let lacked =
      List.count(labels, ~f=l => !List.mem(names, l, ~equal=String.equal));
    open_entries > 0 && lacked <= open_entries ? None : Some(names);
  | None => None
  };

/* Why a tuple of type `syn` does not fit the tuple type `ana`, when their
   shapes differ: their sizes and, if the tuple has labels, the labels it is
   missing. A label it should not have is not said here: it is marked on its
   own entry. None when either is not a tuple, or is the empty one, or their
   sizes agree and no label is missing: the types say more. No label is
   missing when either has a label hole (see has_label_hole), as it could
   be any of them. */
let shape_mismatch_message =
    (ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t): option(string) => {
  let labels = (ty: Typ.t) =>
    switch (MatchedTyp.head(ctx, ty).term) {
    | Prod([_, ..._] as tys) =>
      Some((
        List.map(tys, ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst)),
        List.exists(tys, ~f=has_label_hole),
      ))
    | Prod([])
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => None
    };
  switch (labels(ana), labels(syn)) {
  | (Some((expected, ana_has_hole)), Some((actual, syn_has_hole))) =>
    let expected_names = List.filter_opt(expected);
    let actual_names = List.filter_opt(actual);
    let not_in = (names, name) =>
      !List.mem(names, name, ~equal=String.equal);
    let missing =
      List.is_empty(actual_names) || ana_has_hole || syn_has_hole
        ? [] : List.filter(expected_names, ~f=not_in(actual_names));
    let size = labels => {
      let n = List.length(labels);
      Printf.sprintf("%d element%s", n, n == 1 ? "" : "s");
    };
    let quoted = names =>
      String.concat(
        ~sep=", ",
        List.map(names, ~f=Token.quote_label_when_necessary),
      );
    let sizes =
      List.length(expected) == List.length(actual)
        ? None
        : Some(
            Printf.sprintf(
              "Expecting a tuple of %s but got %s",
              size(expected),
              size(actual),
            ),
          );
    let labels = names =>
      (List.length(names) == 1 ? "label " : "labels ") ++ quoted(names);
    let missing_labels =
      List.is_empty(missing) ? None : Some("missing " ++ labels(missing));
    switch (sizes, missing_labels) {
    | (None, None) => None
    | (Some(sizes), None) => Some(sizes)
    | (Some(sizes), Some(missing_labels)) =>
      Some(sizes ++ "; " ++ missing_labels)
    | (None, Some(missing_labels)) =>
      Some(
        String.capitalize(missing_labels)
        ++ "; expecting "
        ++ labels(expected_names),
      )
    };
  | _ => None
  };
};

/* Apply inferred_label to an info record and update the map if needed.
   Works for both exp and pat by taking updater functions. */
let apply_inferred_label_exp =
    (~inferred_label: option(string), info: Info.exp, m: Map.t)
    : (Info.exp, Map.t) =>
  switch (inferred_label) {
  | Some(_) =>
    let info = {
      ...info,
      inferred_label,
    };
    let m = Map.add_info(Exp.info_ids(info.user_term), InfoExp(info), m);
    (info, m);
  | None => (info, m)
  };

let apply_inferred_label_pat =
    (~inferred_label: option(string), info: Info.pat, m: Map.t)
    : (Info.pat, Map.t) =>
  switch (inferred_label) {
  | Some(_) =>
    let info = {
      ...info,
      inferred_label,
    };
    let m = Map.add_info(Pat.info_ids(info.user_term), InfoPat(info), m);
    (info, m);
  | None => (info, m)
  };
