/* Labeled tuple statics shared by the Exp and Pat tuple cases. */

module Map = StaticsBase.Map;
module Info = StaticsBase.Info;

/* The first label a tuple has of each name. A later one of the name repeats it.
   The first has the label's place in the tuple, so the later ones are marked. */
type first_labels = String.Map.t(Label.t);
let no_labels: first_labels = String.Map.empty;
let first_labels = (entries: list(TupleEntry.t('e))): first_labels =>
  List.fold(entries, ~init=no_labels, ~f=(first, entry) =>
    switch (entry) {
    | Grammar.Labeled(_, { term: Label(name), _ } as l, _) =>
      Core.Map.mem(first, name)
        ? first : Core.Map.set(first, ~key=name, ~data=l)
    | Labeled(
        _,
        { term: ExplicitNonlabel | EmptyHole | Invalid(_) | MultiHole(_), _ },
        _,
      )
    | Unlabeled(_) => first
    }
  );
/* Told by the label itself, as the labels of a type may have no ids of their
   own */
let is_repeated = (first: first_labels, l: Label.t): bool =>
  Label.name(l)
  |> Option.bind(~f=Core.Map.find(first))
  |> Option.exists(~f=l' => !phys_equal(l, l'));
/* How many of the entries repeat no label */
let count_distinct = (entries: list(TupleEntry.t('e))): int => {
  let first = first_labels(entries);
  List.count(entries, ~f=entry =>
    switch (entry) {
    | Labeled(_, l, _) => !is_repeated(first, l)
    | Unlabeled(_) => true
    }
  );
};

/* The labels a tuple may have, in the order of its type, and as a set, as each
   of its entries is looked up */
type expected_labels = {
  names: list(string),
  set: String.Set.t,
};
let expected_labels = (names: list(string)): expected_labels => {
  names,
  set: String.Set.of_list(names),
};

/* The errors on a tuple entry's label, one at most: that the analyzed type
   lacks it, or else that it repeats one of the tuple's `first_labels`. The
   tuple's own marks say what that does to its shape. */
let check_label =
    (
      ~expected_labels: option(expected_labels),
      ~first_labels: first_labels,
      l: Label.t,
    )
    : list(Mark.t) =>
  switch (l.term) {
  | Label(name) =>
    switch (expected_labels) {
    | Some({ names, set }) when !Set.mem(set, name) => [
        InvalidLabel(name, names),
      ]
    | Some(_)
    | None =>
      is_repeated(first_labels, l)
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

/* Whether no tuple is of type `ty`. A type not known yet may still turn out
   to be a tuple type. */
let is_no_tuple = (ctx: Ctx.t, ty: Typ.t): bool =>
  switch (MatchedTyp.head(ctx, ty).term) {
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Label(_)
  | Poly(_)
  | ProofOf(_) => true
  | Prod(_)
  | Unknown(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* What the value of a tuple's only entry is expected to be, whatever the
   entry's label: the field of a tuple type of one field, or [ana] itself
   where no tuple is expected, as (1) is just 1. */
let sole_value_type = (ctx: Ctx.t, ana: Typ.t): option(Typ.t) =>
  switch (MatchedTyp.head(ctx, ana).term) {
  | Prod([field]) => Some(TupleEntry.value(field))
  | Prod([])
  | Prod([_, _, ..._]) => None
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
  | Sig(_) => is_no_tuple(ctx, ana) ? Some(ana) : None
  };

/* The field of a tuple type with one labeled field, and its label and type */
let sole_labeled_field =
    (ctx: Ctx.t, ana: Typ.t)
    : option((TupleEntry.t(Typ.t), LabeledTuple.label, Typ.t)) =>
  switch (Typ.tuple_type(Typ.weak_head_normalize(ctx, ana))) {
  | Entries([entry]) =>
    Typ.match_tup_label(entry)
    |> Option.map(~f=((label, ty)) => (entry, label, ty))
  | Entries([] | [_, _, ..._])
  | MayBeTuple
  | NoTuple => None
  };

/* Whether a tuple whose only entry is of type `entry` has the wrong label for
   a tuple type whose only field is of type `field`, as (a=1) has for (b=Int).
   It is not the value of that field with its label left out, as (a=1) is for
   (b=(a=Int)): no tuple is of type `field`. */
let mislabels_sole_field =
    (ctx: Ctx.t, ~field: Typ.t, entry: TupleEntry.t(Typ.t)): bool =>
  Option.is_some(Typ.match_tup_label(entry)) && is_no_tuple(ctx, field);

/* The labels a tuple with these entries, analyzed against [ana], may have,
   if they are known. An open entry of [ana] may take a label [ana] lacks:
   while the tuple has no more such labels than [ana] has open entries, this
   is None and the tuple's type says whether they fit. None too when [ana] is
   not a product, except that a single entry may have no label where no tuple
   is expected. */
let expected_labels_of_ana =
    (ctx: Ctx.t, ana: Typ.t, entries: list(TupleEntry.t('e)))
    : option(expected_labels) =>
  switch (product_labels(ctx, ana), entries) {
  | (Some((names, open_entries)), _) =>
    let expected = expected_labels(names);
    let lacked =
      List.filter_map(entries, ~f=TupleEntry.known_label_name)
      |> List.count(~f=l => !Set.mem(expected.set, l));
    open_entries > 0 && lacked <= open_entries ? None : Some(expected);
  | (None, [_]) =>
    is_no_tuple(ctx, ana) ? Some(expected_labels([])) : None
  | (None, [] | [_, _, ..._]) => None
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

type partial_application = {
  fields: list(TupleEntry.t(Typ.t)),
  args: list(TupleEntry.t(Exp.t)),
  left: Typ.t,
  to_cast: bool,
};
let partial_application =
    (
      fields: list(TupleEntry.t(Typ.t)),
      written: list(TupleEntry.t(Exp.t)),
    )
    : partial_application => {
  let is_left = arg => Exp.is_deferral(TupleEntry.value(arg));
  /* Each argument's place among those written, with its field */
  let places =
    List.mapi(written, ~f=(i, arg) => TupleEntry.map(_ => i, arg))
    |> Typ.align_entries(fields)
    |> List.map(~f=TupleEntry.value);
  let aligned = Typ.align_entries(fields, written);
  let by_field = List.zip_exn(fields, aligned);
  let as_written =
    List.zip_exn(places, by_field)
    |> List.sort(~compare=((i, _), (j, _)) => Int.compare(i, j))
    |> List.map(~f=snd);

  /* A label that comes with the rest moves the arguments without one, as in
     f(c=1, 2, 3). It moves none if there is only one, nor if all are still to
     come, so that they are arranged with it. Otherwise what is left without a
     label is given by position. */
  let has_place = ((field, arg)) =>
    switch (
      TupleEntry.known_label_name(field),
      TupleEntry.known_label_name(arg),
    ) {
    | (Some(name), Some(name')) => String.equal(name, name')
    | (Some(_) | None, _) => false
    };
  let has_no_place =
    List.zip_exn(List.map(as_written, ~f=fst), written)
    |> List.filter(~f=x => !has_place(x))
    |> List.map(~f=snd);
  let settled =
    List.for_all(fields, ~f=Typ.is_open_entry)
    || List.length(has_no_place) <= 1
    || List.for_all(has_no_place, ~f=is_left)
    && List.length(has_no_place) == List.count(written, ~f=is_left);
  let left =
    List.zip_exn(written, as_written)
    |> List.filter(~f=((arg, _)) => is_left(arg))
    |> List.map(~f=((arg, (field, _))) =>
         switch (
           TupleEntry.line_up(
             Typ.label_claim(field),
             TupleEntry.term_claim(arg),
           )
         ) {
         | Agree(_)
             when !settled && Option.is_some(TupleEntry.unlabeled_value(arg)) =>
           Typ.closed_if(true, Unlabeled(TupleEntry.value(field)))
         | Agree(slot)
         | NotKnownYet(slot) =>
           TupleEntry.with_slot(slot, TupleEntry.value(field))
         /* an error of its own */
         | Differ => field
         }
       );
  /* The evaluator takes them in the order written if the names say where each
     goes, and otherwise finds the place of a label. */
  let reordered =
    !List.is_sorted(places, ~compare=Int.compare)
    && Option.is_some(
         TupleEntry.in_order_of_names(
           ~place=Typ.label_claim,
           ~entry=TupleEntry.term_claim,
           fields,
           aligned,
         ),
       );
  let (fields, args) = List.unzip(reordered ? as_written : by_field);
  {
    fields,
    args,
    left:
      switch (left) {
      /* a single one is a value by itself */
      | [field] => TupleEntry.value(field)
      | []
      | [_, _, ..._] => Prod(left) |> Typ.temp
      },
    to_cast:
      reordered
      || List.exists(by_field, ~f=((field, arg)) =>
           !
             TupleEntry.may_line_up(
               Typ.label_claim(field),
               TupleEntry.term_claim(arg),
             )
         ),
  };
};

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
   result says so. A single entry's label, unexpected or malformed, is always
   all that is wrong: its mark says which label is expected, if any. */
let match_entries =
    (
      ctx: Ctx.t,
      ~expected_labels: option(expected_labels),
      ana: Typ.t,
      entries: list(TupleEntry.t('e)),
    )
    : (
        list((option(string), TupleEntry.t('e))),
        list(TupleEntry.t(Typ.t)),
        bool,
      ) => {
  let first_labels =
    Option.is_some(product_labels(ctx, ana))
      ? first_labels(entries) : no_labels;
  let unexpected = (entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(_, l, _) =>
      !List.is_empty(check_label(~expected_labels, ~first_labels, l))
    | Unlabeled(_) => false
    };
  /* What an entry is matched by. A repeated label is matched like one that
     ana does not have, so that it takes no other entry's place: as a name no
     label has. */
  let claim = (entry: TupleEntry.t('e)): TupleEntry.claim =>
    switch (entry) {
    | Labeled(eq, l, _) when is_repeated(first_labels, l) =>
      Written(eq, Label.temp(Label("")))
    | Labeled(_)
    | Unlabeled(_) => TupleEntry.term_claim(entry)
    };
  let nothing_expected = Grammar.Unlabeled(Unknown(Internal) |> Typ.temp);
  /* An unlabeled entry matched to a labeled field records the label it is
     inferred to have. */
  let match_with_ana = entries => {
    let (entries, tys) = MatchedTyp.prod_strict(ctx, entries, claim, ana);
    let unnamed = List.map(~f=entry => (None: option(string), entry));
    switch (tys) {
    | None => (unnamed(entries), None)
    | Some(fields) => (
        List.map2_exn(fields, entries, ~f=(field, entry) =>
          (
            Typ.match_tup_label(field)
            |> Option.bind(~f=((name, _)) =>
                 TupleEntry.inferred_label(name, entry)
               ),
            entry,
          )
        ),
        tys,
      )
    };
  };
  /* Its own error, if not one check_label sees */
  let malformed = (entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(_, { term: Invalid(_) | MultiHole(_), _ }, _) => true
    | Labeled(_, { term: Label(_) | ExplicitNonlabel | EmptyHole, _ }, _)
    | Unlabeled(_) => false
    };
  let sole_value_type =
    switch (entries) {
    | [entry] when unexpected(entry) || malformed(entry) =>
      sole_value_type(ctx, ana)
    | [_]
    | []
    | [_, _, ..._] => None
    };
  let (matched, tys, fits_without_unexpected) =
    switch (sole_value_type, List.exists(entries, ~f=unexpected)) {
    | (Some(ty), _) => (
        List.map(entries, ~f=entry => (None, entry)),
        Some([Grammar.Unlabeled(ty)]),
        true,
      )
    | (None, false) =>
      let (matched, tys) = match_with_ana(entries);
      (matched, tys, false);
    | (None, true) =>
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
                [(None, entry), ...acc],
                [nothing_expected, ...tys],
                rest,
              )
            | (false, [(entry', ty), ...rest]) => (
                [entry', ...acc],
                [ty, ...tys],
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
        (List.rev(matched), Some(List.rev(tys)), false);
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
