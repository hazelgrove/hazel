/* Shared helpers for labeled tuple statics logic.
   These factor out the duplicated patterns in the Exp and Pat Tuple/TupLabel cases. */

module Map = StaticsBase.Map;
module Info = StaticsBase.Info;

let decompose_label_mode = (ctx: Ctx.t, ana: Typ.t): (Typ.t, Typ.t) =>
  switch (MatchedTyp.label(ctx, ana)) {
  | Some((labmode, val_mode)) => (labmode, val_mode)
  | _ => (Unknown(SynSwitch) |> Typ.temp, Unknown(Internal) |> Typ.temp)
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
  Option.filter(singleton_entry(ctx, ana), ~f=_ =>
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
   sizes agree and no label is missing: the types say more. */
let shape_mismatch_message =
    (ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t): option(string) => {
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
    | Sig(_) => None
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

/* Compute invalid labels (labels not in the expected set). */
let compute_invalid_labels =
    (
      ~match_tup_label: 'a => option((string, 'b)),
      ~expected_labels: option(list(string)),
      items: list('a),
    )
    : list(string) =>
  switch (expected_labels) {
  | None => []
  | Some(expected) =>
    List.filter_map(
      ~f=
        item =>
          switch (match_tup_label(item)) {
          | Some((name, _))
              when !List.mem(expected, name, ~equal=String.equal) =>
            Some(name)
          | _ => None
          },
      items,
    )
  };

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
   TupleLabelError mark its labels earn. */
let tuple_syn_type =
    (
      ~duplicate_labels: list(string),
      ~invalid_labels: list(string),
      ~malformed_labels: list(Any.t),
      ty_list: list(Typ.t),
    )
    : (Typ.t, list(Mark.t)) => {
  let ty_list = Typ.remove_duplicate_labels(~duplicate_labels, ty_list);
  let prod_ty = Prod(ty_list) |> Typ.temp;
  let marks =
    List.is_empty(malformed_labels)
    && List.is_empty(duplicate_labels)
    && List.is_empty(invalid_labels)
      ? []
      : [
        Mark.TupleLabelError({
          malformed_labels,
          duplicate_labels,
          invalid_labels,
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
