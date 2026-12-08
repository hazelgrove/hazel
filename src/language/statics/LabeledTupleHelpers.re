/* Labeled tuple alignment helpers for elaboration.
   These depend on Ctx and Typ.normalize so they live in the statics layer
   rather than in the generic LabeledTuple term utility. */

/* Align an elaborated expression with an expected labeled tuple type.
   Recursively rearranges and wraps tuple elements to match the expected labels. */
let align_exp = (ctx: Ctx.t, expected_ty: Typ.t, exp: Exp.t): Exp.t => {
  let rec align = (ty, exp) => Option.value(go([], ty, exp), ~default=exp)
  and go = (seen, expected_ty, exp: Exp.t): option(Exp.t) =>
    switch (Typ.term_of(MatchedTyp.head(ctx, expected_ty))) {
    | Prod(tys) =>
      let align_entry = (expected_entry, exp_entry) =>
        switch (Typ.match_tup_label(expected_entry)) {
        | Some((label, inner_ty)) =>
          switch (Exp.match_tup_label(exp_entry)) {
          | Some((label', inner_exp)) when String.equal(label, label') =>
            TupLabel(Label(label) |> Exp.fresh, align(inner_ty, inner_exp))
            |> Exp.fresh
          | _ =>
            TupLabel(Label(label) |> Exp.fresh, align(inner_ty, exp_entry))
            |> Exp.fresh
          }
        | None => align(expected_entry, exp_entry)
        };
      switch (exp.term) {
      | Parens(inner) => Some(align(expected_ty, inner))
      | Tuple(ds) =>
        let arranged =
          LabeledTuple.rearrange(
            Typ.match_tup_label, Exp.match_tup_label, tys, ds, (label, body) => {
            TupLabel(Label(label) |> Exp.fresh, body) |> Exp.fresh
          });
        let arranged =
          List.length(tys) == List.length(arranged)
            ? List.map2_exn(tys, arranged, ~f=align_entry) : arranged;
        Some({
          /* Preserve the input Tuple's id on the rearranged outer. This puts
           * the rearranged result under a user-source id that's in info_map,
           * so the incremental evaluator can cache it and `newly_dirty_vars`
           * can detect value changes by comparing at this id directly (without
           * having to walk every descendant). */
          ...exp,
          term: Tuple(arranged),
        });
      | _ =>
        switch (tys) {
        | [ty] =>
          switch (Typ.match_tup_label(ty), Exp.match_tup_label(exp)) {
          | (Some((label, inner_ty)), Some((label', inner_exp)))
              when String.equal(label, label') =>
            Some(
              Tuple([
                TupLabel(
                  Label(label) |> Exp.fresh,
                  align(inner_ty, inner_exp),
                )
                |> Exp.fresh,
              ])
              |> Exp.fresh,
            )
          | (Some((label, inner_ty)), _) =>
            /* Implicit wrapping keeps the same expression. If it cycles
               through a recursive type, abandon those wrappers. Recursing
               into a real child starts a fresh chain via align. */
            let normalized = Typ.weak_head_normalize(ctx, expected_ty);
            let next_seen =
              switch (Typ.term_of(normalized)) {
              | Rec(_) when List.exists(seen, ~f=Typ.equal(normalized)) =>
                None
              | Rec(_) => Some([normalized, ...seen])
              | _ => Some(seen)
              };
            Option.bind(next_seen, ~f=seen => go(seen, inner_ty, exp))
            |> Option.map(~f=inner =>
                 Tuple([
                   TupLabel(Label(label) |> Exp.fresh, inner) |> Exp.fresh,
                 ])
                 |> Exp.fresh
               );
          | _ => Some(exp)
          }
        | _ => Some(exp)
        }
      };
    | _ => Some(exp)
    };
  align(expected_ty, exp);
};

/* Check if an elaborated expression already matches the expected labeled tuple shape. */
let rec is_aligned_exp = (ctx: Ctx.t, expected_ty: Typ.t, exp: Exp.t): bool =>
  switch (Typ.term_of(MatchedTyp.head(ctx, expected_ty))) {
  | Prod(tys) =>
    switch (exp.term) {
    | Parens(_) => false
    | Tuple(ds) =>
      List.length(tys) == List.length(ds)
      && List.for_all2_exn(tys, ds, ~f=(expected_entry, exp_entry) =>
           switch (Typ.match_tup_label(expected_entry)) {
           | Some((label, inner_ty)) =>
             switch (Exp.match_tup_label(exp_entry)) {
             | Some((label', inner_exp)) when String.equal(label, label') =>
               is_aligned_exp(ctx, inner_ty, inner_exp)
             | _ => false
             }
           | None => is_aligned_exp(ctx, expected_entry, exp_entry)
           }
         )
    | _ => false
    }
  | _ => true
  };

/* Align only when the expression is not already in the expected shape. */
let align_exp_if_needed = (ctx: Ctx.t, expected_ty: Typ.t, exp: Exp.t): Exp.t =>
  is_aligned_exp(ctx, expected_ty, exp)
    ? exp : align_exp(ctx, expected_ty, exp);

let derive_label_inference_info = (original_labels, new_labels) => {
  let introduced_labels =
    List.filter(
      ~f=
        l =>
          !
            List.mem(
              List.filter_map(~f=Fn.id, original_labels),
              l,
              ~equal=String.equal,
            ),
      List.filter_map(~f=Fn.id, new_labels),
    );
  let reordered =
    !
      List.equal(
        (a, b) => {
          switch (a, b) {
          | (Some(a), Some(b)) => String.equal(a, b)
          | (Some(a), None) =>
            List.mem(introduced_labels, a, ~equal=String.equal)
          | (None, Some(_)) => false
          | (None, None) => true
          }
        },
        new_labels,
        original_labels,
      );
  Info.MultiLabelInference({
    reordered,
    introduced_labels,
  });
};

/* Lift a pattern into a singleton labeled tuple and preserve original status. */
let autolabel_singleton_pat =
    (
      ~analyze_original,
      ~analyze_elaborated,
      ~store_info,
      upat: Pat.t,
      ~inner_ty,
      ~ana,
      ~label,
      m,
    ) => {
  let (term, rewrap) = Pat.unwrap(upat);
  let original_pattern = Pat.fresh(term);
  let (original_info: Info.pat, _, m) =
    analyze_original(~ana=inner_ty, original_pattern, m);
  let elaborated_pat =
    rewrap(
      Tuple([
        TupLabel(Label(label) |> Pat.fresh, original_pattern) |> Pat.fresh,
      ]),
    );
  let (info: Info.pat, _, m) = analyze_elaborated(~ana, elaborated_pat, m);
  let info = {
    ...info,
    message: original_info.message,
    label_inference:
      Some(
        SingletonLabelInference({
          label,
          pre_labeled_info: original_info,
        }),
      ),
  };
  (info, elaborated_pat, store_info(elaborated_pat, info, m));
};
