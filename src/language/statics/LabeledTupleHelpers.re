/* Labeled tuple alignment helpers for elaboration.
   These depend on Ctx and Typ.normalize so they live in the statics layer
   rather than in the generic LabeledTuple term utility. */

/* Align an elaborated expression with an expected labeled tuple type.
   Recursively rearranges and wraps tuple elements to match the expected labels. */
let align_exp = (ctx: Ctx.t, expected_ty: Typ.t, exp: Exp.t): Exp.t => {
  let rec align = (ty, exp) =>
    switch (go([], ty, exp)) {
    | Ok(aligned) => aligned
    | Error(_) => exp
    }
  and go = (seen, expected_ty, exp: Exp.t): Result.t(Exp.t, Typ.t) => {
    let normalized = Typ.weak_head_normalize(ctx, expected_ty);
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
      | Parens(inner) => Ok(align(expected_ty, inner))
      | Tuple(ds) =>
        let arranged =
          LabeledTuple.rearrange(
            Typ.match_tup_label, Exp.match_tup_label, tys, ds, (label, body) => {
            TupLabel(Label(label) |> Exp.fresh, body) |> Exp.fresh
          });
        let arranged =
          List.length(tys) == List.length(arranged)
            ? List.map2_exn(tys, arranged, ~f=align_entry) : arranged;
        Ok({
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
            Ok(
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
            /* Implicit wrapping keeps the same expression. Unwind to the
               first visit to the repeated type so wrappers outside the
               cycle can still be added. */
            let wrap = inner =>
              Tuple([
                TupLabel(Label(label) |> Exp.fresh, inner) |> Exp.fresh,
              ])
              |> Exp.fresh;
            /* Arguments can grow at each visit, as in R(a) = (x=R([a])). */
            switch (Typ.recursive_head(normalized)) {
            | Some(head) when List.exists(seen, ~f=Typ.equal(head)) =>
              Error(head)
            | Some(head) =>
              switch (go([head, ...seen], inner_ty, exp)) {
              | Ok(inner) => Ok(wrap(inner))
              | Error(cycled) when Typ.equal(cycled, head) => Ok(exp)
              | Error(_) as error => error
              }
            | None => go(seen, inner_ty, exp) |> Result.map(~f=wrap)
            };
          | _ => Ok(exp)
          }
        | _ => Ok(exp)
        }
      };
    | _ => Ok(exp)
    };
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
              List.filter_opt(original_labels),
              l,
              ~equal=String.equal,
            ),
      List.filter_opt(new_labels),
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

/* Lift a pattern into a singleton labeled tuple and preserve original status,
   as [recorded_info] gives it once [analyze] has been through the lifted
   pattern. To analyze the original by itself as well would double the work at
   each level of a nested pattern. */
let autolabel_singleton_pat =
    (~analyze, ~recorded_info, ~store_info, upat: Pat.t, ~label, m) => {
  let (term, rewrap) = Pat.unwrap(upat);
  let original_pattern = Pat.fresh(term);
  let elaborated_pat =
    rewrap(
      Tuple([
        TupLabel(Label(label) |> Pat.fresh, original_pattern) |> Pat.fresh,
      ]),
    );
  let (info: Info.pat, _, m) = analyze(elaborated_pat, m);
  let original_info =
    Option.value(recorded_info(original_pattern, m), ~default=info);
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
