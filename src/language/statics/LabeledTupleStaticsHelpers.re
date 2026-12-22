/* Labeled tuple statics shared by the Exp and Pat tuple cases. */

module Map = StaticsBase.Map;
module Info = StaticsBase.Info;

/* The written labels that repeat an earlier entry's. The earlier one has the
   label's place in the tuple, so these are the ones marked. */
let repeated_labels = (entries: list(TupleEntry.t('e))): list(Label.t) => {
  let (_, repeated) =
    List.fold(
      entries, ~init=(String.Set.empty, []), ~f=((seen, repeated), entry) =>
      switch (entry) {
      | Grammar.Labeled(_, { term: Label(name), _ } as l, _) =>
        Set.mem(seen, name)
          ? (seen, [l, ...repeated]) : (Set.add(seen, name), repeated)
      | Labeled(
          _,
          {
            term: ExplicitNonlabel | EmptyHole | Invalid(_) | MultiHole(_),
            _,
          },
          _,
        )
      | Unlabeled(_) => (seen, repeated)
      }
    );
  repeated;
};

/* The errors on a tuple entry's label, one at most: that the analyzed type
   lacks it, or else that it is one of the tuple's `repeated` labels. The
   tuple's own marks say what that does to its shape. */
let check_label =
    (
      ~expected_labels: option(list(string)),
      ~repeated: list(Label.t),
      l: Label.t,
    )
    : list(Mark.t) =>
  switch (l.term) {
  | Label(name) =>
    switch (expected_labels) {
    | Some(expected) when !List.mem(expected, name, ~equal=String.equal) => [
        InvalidLabel(name, expected),
      ]
    | Some(_)
    | None =>
      List.mem(repeated, l, ~equal=phys_equal)
        ? [DuplicateLabel(name, Label(name) |> Typ.temp)] : []
    }
  | ExplicitNonlabel
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => []
  };

/* The known labels of the product [ana], if it is one, and how many of
   its entries are open (Typ.is_open_entry) */
let product_labels = (ctx: Ctx.t, ana: Typ.t): option((list(string), int)) =>
  switch (MatchedTyp.head(ctx, ana).term) {
  | Prod(ts) =>
    let names =
      List.filter_map(
        ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
        ts,
      );
    let open_entries = List.count(ts, ~f=Typ.is_open_entry);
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
   own label. None when either is not a tuple, or is the empty one, or their
   sizes agree and no label is missing: the types say more. No label is
   missing when either has a label hole, as it could be any of them. The
   tuple's size is `written_size` if it is given, as syn leaves out repeated
   labels. */
let shape_mismatch_message =
    (~written_size=?, ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t): option(string) => {
  let labels = (ty: Typ.t) =>
    switch (MatchedTyp.head(ctx, ty).term) {
    | Prod([_, ..._] as tys) =>
      Some((
        List.map(tys, ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst)),
        List.exists(tys, ~f=TupleEntry.label_unknown),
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
    let expected_size = List.length(expected);
    let actual_size =
      Option.value(written_size, ~default=List.length(actual));
    let size = n => Printf.sprintf("%d element%s", n, n == 1 ? "" : "s");
    let quoted = names =>
      String.concat(
        ~sep=", ",
        List.map(names, ~f=Token.quote_label_when_necessary),
      );
    let sizes =
      expected_size == actual_size
        ? None
        : Some(
            Printf.sprintf(
              "Expecting a tuple of %s but got %s",
              size(expected_size),
              size(actual_size),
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

/* Whether the labels a tuple repeats say all there is to say about why it
   does not fit `ana`: ana is a tuple type of a size the tuple has, counting
   all of its entries, as many as are `written`, or only some or none of those
   that repeat a label, which leaves out all but the `distinct` ones its type
   has. A tuple of any other size is the wrong size whatever its labels
   are. */
let repeats_explain_misfit =
    (ctx: Ctx.t, ~ana: Typ.t, ~written: int, ~distinct: int): bool =>
  distinct < written
  && (
    switch (MatchedTyp.head(ctx, ana).term) {
    | Prod(tys) =>
      let expected = List.length(tys);
      distinct <= expected && expected <= written;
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
    | Sig(_) => false
    }
  );

/* Match a tuple's entries with the tuple type `ana` it is expected to be:
   each entry in the order it was matched in, with the label it is inferred to
   have, if any, and the entries' expected types in that order.

   An entry whose label ana does not have (it is not among expected_labels),
   or that repeats an earlier entry's where ana is a tuple type, is marked on
   its label (check_label) and expects nothing. If the tuple fits ana once
   those entries are left out, the rest are matched without them, so each is
   still checked against its own type, though the tuple is still too long. If
   they fit by position with their labels set aside, where no label is
   expected, their labels are all that is wrong with the tuple, and the third
   result says so. */
let match_entries =
    (
      ctx: Ctx.t,
      ~expected_labels: option(list(string)),
      ana: Typ.t,
      entries: list(TupleEntry.t('e)),
    )
    : (
        list((option(string), TupleEntry.t('e))),
        list(TupleEntry.t(Typ.t)),
        bool,
      ) => {
  let repeated =
    Option.is_some(product_labels(ctx, ana))
      ? repeated_labels(entries) : [];
  let unexpected = (entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(_, l, _) =>
      !List.is_empty(check_label(~expected_labels, ~repeated, l))
    | Unlabeled(_) => false
    };
  /* The label an entry is matched by. A repeated one is matched like one that
     ana does not have, so that it takes no other entry's place: by a name no
     label has. */
  let matched_label = (entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(_, l, _) when List.mem(repeated, l, ~equal=phys_equal) =>
      Some("")
    | Labeled(_)
    | Unlabeled(_) => TupleEntry.known_label_name(entry)
    };
  let nothing_expected = Grammar.Unlabeled(Unknown(Internal) |> Typ.temp);
  /* An unlabeled entry matched to a labeled field records the label it is
     inferred to have. */
  let match_with_ana = entries =>
    MatchedTyp.prod_strict(
      ctx,
      List.map(~f=entry => (None: option(string), entry), entries),
      ((_, entry) as matched) =>
        matched_label(entry) |> Option.map(~f=name => (name, matched)),
      ana,
      (name, (_, entry)) =>
        (TupleEntry.inferred_label(name, entry), entry),
    );
  let (matched, tys, fits_without_unexpected) =
    switch (List.exists(entries, ~f=unexpected)) {
    | false =>
      let (matched, tys) = match_with_ana(entries);
      (matched, tys, false);
    | true =>
      switch (
        match_with_ana(List.filter(entries, ~f=entry => !unexpected(entry)))
      ) {
      | (matched, Some(matched_tys)) =>
        /* Back in the written order, the matched entries in the order
           they were matched in. */
        let (matched, tys, _) =
          List.fold(
            entries,
            ~init=([], [], List.zip_exn(matched, matched_tys)),
            ~f=((acc, tys, rest), entry) =>
            switch (unexpected(entry), rest) {
            | (true, _) => (
                acc @ [(None, entry)],
                tys @ [nothing_expected],
                rest,
              )
            | (false, [(entry', ty), ...rest]) => (
                acc @ [entry'],
                tys @ [ty],
                rest,
              )
            | (false, []) =>
              failwith(
                "match_entries: fewer entries matched than were expected",
              )
            }
          );
        /* Each unexpected label is marked on its own, but the tuple still
           has more entries than expected, which is marked on it. */
        (matched, Some(tys), false);
      | (_, None) =>
        /* Matched as written, as in (a=1, 2) against (Int, Int). If each
           unexpected entry lands where no label is expected, and the others
           fit, its label is all that is wrong with it: its value is checked
           against its place's type. */
        let (matched, tys) = match_with_ana(entries);
        let fits =
          Option.exists(
            tys,
            ~f=
              List.for_all2_exn(matched, ~f=((_, entry), ty) =>
                Typ.entry_may_fit(
                  ~label_is_marked=unexpected(entry),
                  ty,
                  entry,
                )
              ),
          );
        /* If not, an unexpected entry still expects nothing. */
        let tys =
          fits
            ? tys
            : Option.map(tys, ~f=tys =>
                List.map2_exn(matched, tys, ~f=((_, entry), ty) =>
                  unexpected(entry) ? nothing_expected : ty
                )
              );
        (matched, tys, fits);
      }
    };
  let tys =
    Option.value(tys, ~default=List.map(matched, ~f=_ => nothing_expected));
  (matched, tys, fits_without_unexpected);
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
