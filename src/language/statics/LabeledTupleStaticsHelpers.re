/* Shared helpers for labeled tuple statics logic.
   These factor out the duplicated patterns in the Exp and Pat Tuple/TupLabel cases. */

module Map = StaticsBase.Map;
module Info = StaticsBase.Info;

let decompose_label_mode = (ctx: Ctx.t, ana: Typ.t): (Typ.t, Typ.t) =>
  switch (MatchedTyp.label(ctx, ana)) {
  | Some((labmode, val_mode)) => (labmode, val_mode)
  | _ => (Unknown(SynSwitch) |> Typ.temp, Unknown(Internal) |> Typ.temp)
  };

/* What stands in the label position of a TupLabel. */
type label_position =
  | LabelName(string)
  | LabelHole
  | NotALabel;

let exp_label_position = (label: Exp.t): label_position =>
  switch (label.term) {
  | Label(name) => LabelName(name)
  | EmptyHole => LabelHole
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => NotALabel
  };

let pat_label_position = (label: Pat.t): label_position =>
  switch (label.term) {
  | Label(name) => LabelName(name)
  | EmptyHole => LabelHole
  | Invalid(_)
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Ap(_)
  | Asc(_) => NotALabel
  };

/* Validate a label name against expected/duplicate label lists.
   Returns (elab_syn_ty, marks, is_invalid) for the label itself. */
let validate_label_name =
    (
      ~name: string,
      ~expected_labels: option(list(string)),
      ~duplicate_labels: list(string),
    )
    : (Typ.t, list(Mark.t), bool) =>
  switch (expected_labels) {
  | Some(expected) when !List.mem(expected, name, ~equal=String.equal) => (
      SynTy.unknown_internal(),
      [Mark.InvalidLabel(name, expected)],
      true,
    )
  | _ =>
    List.mem(duplicate_labels, name, ~equal=String.equal)
      ? (
        Label(name) |> Typ.temp,
        [Mark.DuplicateLabel(name, Label(name) |> Typ.temp)],
        false,
      )
      : (Label(name) |> Typ.temp, [], false)
  };

/* The type of a labeled entry whose value has type `value_ty`. */
let tup_label_type =
    (~lab_name: option(string), ~label_is_empty_hole: bool, value_ty: Typ.t)
    : Typ.t => {
  let label: Typ.t =
    switch (lab_name) {
    | Some(name) => Label(name) |> Typ.temp
    | None when label_is_empty_hole => Unknown(SynSwitch) |> Typ.temp
    | None => Unknown(Internal) |> Typ.temp
    };
  TupLabel(label, value_ty) |> Typ.temp;
};

/* The type of a tuple of the one entry [l], of type [value_ty]. */
let singleton_type = (l: LabeledTuple.label, value_ty: Typ.t): Typ.t =>
  Prod([
    tup_label_type(~lab_name=Some(l), ~label_is_empty_hole=false, value_ty),
  ])
  |> Typ.temp;

/* The syn type of a TupLabel node, given its value's syn type, and the marks
   its label earns. */
let tup_label_syn_type =
    (
      ~lab_name: option(string),
      ~label_invalid: bool,
      ~duplicate_labels: list(string),
      ~value_ty: Typ.t,
      ~label_is_empty_hole: bool,
      ~malformed_source: Any.t,
    )
    : (Typ.t, list(Mark.t)) => {
  let typ = tup_label_type(~lab_name, ~label_is_empty_hole, value_ty);
  let error =
      (~malformed_labels=[], ~duplicate_labels=[], ~invalid_labels=[], ()) =>
    Mark.TupleLabelError({
      malformed_labels,
      duplicate_labels,
      invalid_labels,
      typ,
    });
  let marks =
    switch (lab_name) {
    | Some(name) when label_invalid => [error(~invalid_labels=[name], ())]
    | Some(name) when List.mem(duplicate_labels, name, ~equal=String.equal) => [
        error(~duplicate_labels=[name], ()),
      ]
    | Some(_) => []
    | None when label_is_empty_hole => []
    | None => [error(~malformed_labels=[malformed_source], ())]
    };
  (typ, marks);
};

/* Standalone TupLabel variant (no expected/duplicate labels to check) */
let standalone_tup_label_syn_type =
    (
      ~lab_name: option(string),
      ~value_ty: Typ.t,
      ~label_is_empty_hole: bool,
      ~malformed_source: Any.t,
    )
    : (Typ.t, list(Mark.t)) =>
  tup_label_syn_type(
    ~lab_name,
    ~label_invalid=false,
    ~duplicate_labels=[],
    ~value_ty,
    ~label_is_empty_hole,
    ~malformed_source,
  );

/* The entry of [ty] if it is a tuple of one labeled entry, a recursive one
   included: the entry's label and type. */
let singleton_entry =
    (ctx: Ctx.t, ty: Typ.t): option((LabeledTuple.label, Typ.t)) =>
  switch (MatchedTyp.head(ctx, ty).term) {
  | Prod([{ term: TupLabel({ term: Label(l), _ }, ty), _ }]) =>
    Some((l, ty))
  /* A value is lifted into one label and nothing else, so no other type, of
     whatever form, has such an entry. */
  | _ => None
  };

/* The entry that a single value or pattern, expected to have the type
   [ana], is lifted into: [singleton_entry(ana)]. None for a recursive type
   that is nothing but such tuples in each other, `type R = (x=R)`, which no
   number of labels would reach the end of. Those are found by the head of
   a family, as its arguments can grow, `R(a) = (x=R([a]))`. */
let lifting_entry =
    (ctx: Ctx.t, ana: Typ.t): option((LabeledTuple.label, Typ.t)) => {
  let recursive_head = ty =>
    Typ.recursive_head(Typ.weak_head_normalize(ctx, ty));
  let rec endless = (seen, ty) =>
    switch (singleton_entry(ctx, ty), recursive_head(ty)) {
    | (None, _) => false
    | (Some((_, inner)), None) => endless(seen, inner)
    | (Some((_, inner)), Some(head)) =>
      List.exists(seen, ~f=Typ.fast_equal(head))
      || endless([head, ...seen], inner)
    };
  /* Asked at every node, and most types are plainly no tuple. */
  Typ.is_own_head(ana)
    ? None
    : Option.filter(singleton_entry(ctx, ana), ~f=_ =>
        Option.is_none(recursive_head(ana)) || !endless([], ana)
      );
};

/* Compute expected labels from an analysis type. */
let expected_labels_of_ana = (ctx: Ctx.t, ana: Typ.t): option(list(string)) =>
  switch (MatchedTyp.head(ctx, ana).term) {
  | Prod(ts) =>
    Some(
      List.filter_map(
        ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
        ts,
      ),
    )
  | _ => None
  };

/* Why a tuple of type `syn` does not fit the tuple type `ana`, when their
   shapes differ: their sizes and, if the tuple has labels, the labels it is
   missing. A label it should not have is not said here: it is marked on its
   own entry. None when either is not a tuple, or is the empty one, or their
   sizes agree and no label is missing: the types say more. The tuple's size
   is `written_size` if it is given, as syn leaves out repeated labels. */
let shape_mismatch_message =
    (~written_size=?, ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t): option(string) => {
  let labels = (ty: Typ.t) =>
    switch (MatchedTyp.head(ctx, ty).term) {
    | Prod([_, ..._] as tys) =>
      Some(
        List.map(tys, ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst)),
      )
    | Prod([])
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_)
    | TypeMember(_) => None
    };
  switch (labels(ana), labels(syn)) {
  | (Some(expected), Some(actual)) =>
    let expected_names = List.filter_opt(expected);
    let actual_names = List.filter_opt(actual);
    let not_in = (names, name) =>
      !List.mem(names, name, ~equal=String.equal);
    let missing =
      List.is_empty(actual_names)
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

/* Whether a label error on a tuple says all there is to say about why it
   does not fit `ana`: ana is a tuple type of a size the tuple has, counting
   all its `entries`, or some or none of those that only repeat a label,
   which its type `syn_tys` leaves out. A tuple of any other size is the
   wrong size whatever its labels are. */
let label_error_explains_misfit =
    (
      ctx: Ctx.t,
      ~ana: Typ.t,
      ~expected_labels: option(list(string)),
      ~entries: list('a),
      ~syn_tys: list(Typ.t),
    )
    : bool =>
  Option.is_some(expected_labels)
  && (
    switch (MatchedTyp.args(ctx, ana, List.length(entries))) {
    | Ok(_) => true
    | Error(expected) =>
      List.length(syn_tys) <= expected && expected <= List.length(entries)
    }
  );

/* Match a tuple's entries with the tuple type `ana` it is expected to be,
   as MatchedTyp.prod does: their expected types, and the entries with any
   labels the match inferred. An entry whose label ana does not have, or
   that repeats an earlier entry's label where ana has labels, is marked
   itself (InvalidLabel or DuplicateLabel) and expects nothing. If the tuple
   fits ana once those entries are left out, the rest are matched without
   them, so each is still checked against its own type, though the tuple is
   still too long. If they fit by position with their labels set aside,
   where no label is expected, their labels are all that is wrong with the
   tuple, and the third result says so. Either way, the entries come back in
   the order they were matched in. */
let match_entries =
    (
      ctx: Ctx.t,
      ~match_tup_label: 'a => option((string, 'a)),
      ~label: (string, (option(string), 'a)) => (option(string), 'a),
      ~expected_labels: option(list(string)),
      ana: Typ.t,
      entries: list('a),
    )
    : (list((option(string), 'a)), list(Typ.t), bool) => {
  /* Where labels are expected, a label repeated from an earlier entry has
     no place of its own either: it is marked as a duplicate, and must not
     take another label's place. */
  let repeats =
    List.fold(entries, ~init=([], []), ~f=((seen, repeats), e) =>
      switch (match_tup_label(e)) {
      | Some((name, _)) when List.mem(seen, name, ~equal=String.equal) => (
          seen,
          [e, ...repeats],
        )
      | Some((name, _)) => ([name, ...seen], repeats)
      | None => (seen, repeats)
      }
    )
    |> snd;
  let unexpected = (e: 'a) =>
    switch (match_tup_label(e), expected_labels) {
    | (Some((name, _)), Some(expected)) =>
      !List.mem(expected, name, ~equal=String.equal)
      || List.exists(repeats, ~f=phys_equal(e))
    | (Some(_), None)
    | (None, _) => false
    };
  let unknown = () => Unknown(Internal) |> Typ.temp;
  let get_label = ((_, e) as entry: (option(string), 'a)) =>
    match_tup_label(e) |> Option.map(~f=((name, _)) => (name, entry));
  let match_with_ana = entries =>
    MatchedTyp.prod_strict(
      ctx,
      List.map(~f=e => (None: option(string), e), entries),
      get_label,
      ana,
      label,
    );
  let (matched, tys, fits_without_unexpected) =
    switch (List.exists(entries, ~f=unexpected)) {
    | false =>
      let (matched, tys) = match_with_ana(entries);
      (matched, tys, false);
    | true =>
      switch (match_with_ana(List.filter(entries, ~f=e => !unexpected(e)))) {
      | (matched, Some(matched_tys)) =>
        /* Back in the written order, the matched entries in the order
           they were matched in. */
        let (matched, tys, _) =
          List.fold(
            entries,
            ~init=([], [], List.zip_exn(matched, matched_tys)),
            ~f=((acc, tys, rest), e) =>
            switch (unexpected(e), rest) {
            | (true, _) => (acc @ [(None, e)], tys @ [unknown()], rest)
            | (false, [(e', ty), ...rest]) => (
                acc @ [e'],
                tys @ [ty],
                rest,
              )
            | (false, []) =>
              failwith(
                "match_entries: fewer entries matched than were expected",
              )
            }
          );
        /* Each unexpected entry is marked on its own, but the tuple still
           has more entries than expected, which is marked on it. */
        (matched, Some(tys), false);
      | (_, None) =>
        /* Matched by position with the unexpected labels set aside, as in
           (a=1, 2) against (Int, Int). If that fits and each unexpected
           entry lands where no label is expected, its label is all that is
           wrong with it: it expects its own label on its place's type, so
           its value is checked against that type. */
        let positional =
          MatchedTyp.prod_strict(
            ctx,
            List.map(~f=e => (None: option(string), e), entries),
            ((_, e) as entry) => unexpected(e) ? None : get_label(entry),
            ana,
            (name, (_, e) as entry) =>
              unexpected(e) ? entry : label(name, entry),
          );
        let own_label_on = (e: 'a, ty: Typ.t) =>
          switch (match_tup_label(e), Typ.match_tup_label(ty)) {
          | (Some((name, _)), None) =>
            Some(TupLabel(Label(name) |> Typ.temp, ty) |> Typ.temp)
          | (Some(_), Some(_))
          | (None, _) => None
          };
        let fitted =
          switch (positional) {
          | (matched, Some(tys)) =>
            List.map2_exn(matched, tys, ~f=((_, e), ty) =>
              unexpected(e) ? own_label_on(e, ty) : Some(ty)
            )
            |> Option.all
            |> Option.map(~f=tys => (matched, tys))
          | (_, None) => None
          };
        switch (fitted) {
        | Some((matched, tys)) => (matched, Some(tys), true)
        | None =>
          /* Matched by position as above, but an unexpected entry still
             expects nothing. Its label is set aside, so a repeated label
             cannot take the place of the label it repeats. */
          let (matched, tys) = positional;
          let tys =
            Option.map(tys, ~f=tys =>
              List.map2_exn(matched, tys, ~f=((_, e), ty) =>
                unexpected(e) ? unknown() : ty
              )
            );
          (matched, tys, false);
        };
      }
    };
  let tys =
    Option.value(
      tys,
      ~default=List.init(List.length(matched), ~f=_ => unknown()),
    );
  (matched, tys, fits_without_unexpected);
};

/* Expand per-occurrence duplicate labels from unique duplicates. */
let expand_duplicate_labels =
    (
      ~match_tup_label: 'a => option((string, 'b)),
      ~unique_duplicates: list(string),
      items: list('a),
    )
    : list(string) =>
  List.filter_map(
    ~f=
      item =>
        switch (match_tup_label(item)) {
        | Some((name, _))
            when List.mem(unique_duplicates, name, ~equal=String.equal) =>
          Some(name)
        | _ => None
        },
    items,
  );

/* Collect malformed label sources from children's TupleLabelError marks. */
let collect_malformed_labels =
    (
      ~has_tup_label: 'info => bool,
      ~get_marks: 'info => list(Mark.t),
      infos: list('info),
    )
    : list(Any.t) =>
  List.fold_left(
    ~f=
      (acc, info) =>
        switch (has_tup_label(info), Mark.highest(get_marks(info))) {
        | (true, Some(Mark.TupleLabelError({ malformed_labels, _ }))) =>
          acc @ malformed_labels
        | _ => acc
        },
    ~init=[],
    infos,
  );

/* The syn type of a Tuple node, given its entries' syn types, and the
   TupleLabelError mark its labels earn. An unexpected label is not among
   them: match_entries leaves it to be marked on its own entry. */
let tuple_syn_type =
    (
      ~duplicate_labels: list(string),
      ~malformed_labels: list(Any.t),
      ty_list: list(Typ.t),
    )
    : (Typ.t, list(Mark.t)) => {
  let ty_list = Typ.remove_duplicate_labels(~duplicate_labels, ty_list);
  let prod_ty = Prod(ty_list) |> Typ.temp;
  let marks =
    List.is_empty(malformed_labels) && List.is_empty(duplicate_labels)
      ? []
      : [
        Mark.TupleLabelError({
          malformed_labels,
          duplicate_labels,
          invalid_labels: [],
          typ: prod_ty,
        }),
      ];
  (prod_ty, marks);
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
    let m = Map.add_info(IdTagged.ids(info.user_term), InfoExp(info), m);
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
    let m = Map.add_info(IdTagged.ids(info.user_term), InfoPat(info), m);
    (info, m);
  | None => (info, m)
  };
