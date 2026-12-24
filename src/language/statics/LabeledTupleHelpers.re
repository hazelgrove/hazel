/* Labeled tuple alignment helpers for elaboration.
   These depend on Ctx and Typ.normalize so they live in the statics layer
   rather than in the generic LabeledTuple term utility. */

/* Whether [actual_ty] already has the singleton label [label], so a non-tuple
   expression of that type must not be wrapped under [label] a second time. */
let has_singleton_label =
    (ctx: Ctx.t, label: string, actual_ty: option(Typ.t)): bool =>
  switch (actual_ty) {
  | Some(actual_ty) =>
    switch (Typ.term_of(MatchedTyp.head(ctx, actual_ty))) {
    | Prod([elt]) =>
      switch (Typ.match_tup_label(elt)) {
      | Some((label', _)) => String.equal(label, label')
      | None => false
      }
    | _ => false
    }
  | None => false
  };

let actual_entry_ty =
    (
      ctx: Ctx.t,
      actual_ty: option(Typ.t),
      index: int,
      label_opt: option(string),
    )
    : option(Typ.t) =>
  switch (actual_ty) {
  | None => None
  | Some(actual_ty) =>
    switch (Typ.term_of(MatchedTyp.head(ctx, actual_ty))) {
    | Prod(actual_tys) =>
      switch (label_opt) {
      | Some(label) =>
        switch (Typ.project_type(actual_tys, label)) {
        | Some(_) as found => found
        | None =>
          List.nth(actual_tys, index)
          |> Option.map(~f=ty =>
               switch (Typ.match_tup_label(ty)) {
               | Some((_, inner)) => inner
               | None => ty
               }
             )
        }
      | None => List.nth(actual_tys, index)
      }
    | _ => None
    }
  };

/* Align an elaborated expression with an expected labeled tuple type.
   Recursively rearranges and wraps tuple elements to match the expected
   labels, leaving non-tuple expressions whose [actual_ty] already carries the
   expected singleton label unwrapped. */
let align_exp =
    (ctx: Ctx.t, ~actual_ty: option(Typ.t)=?, expected_ty: Typ.t, exp: Exp.t)
    : Exp.t => {
  let rec align = (actual_ty, ty, exp) =>
    switch (go([], actual_ty, ty, exp)) {
    | Ok(aligned) => aligned
    | Error(_) => exp
    }
  and go =
      (seen, actual_ty, expected_ty, exp: Exp.t): Result.t(Exp.t, Typ.t) => {
    let normalized = Typ.weak_head_normalize(ctx, expected_ty);
    switch (Typ.term_of(MatchedTyp.head(ctx, expected_ty))) {
    | Prod(tys) =>
      let align_entry = (index, expected_entry, exp_entry) =>
        switch (Typ.match_tup_label(expected_entry)) {
        | Some((label, inner_ty)) =>
          let inner_actual =
            actual_entry_ty(ctx, actual_ty, index, Some(label));
          switch (Exp.match_tup_label(exp_entry)) {
          | Some((label', inner_exp)) when String.equal(label, label') =>
            TupLabel(
              Label(label) |> Exp.fresh,
              align(inner_actual, inner_ty, inner_exp),
            )
            |> Exp.fresh
          | _ =>
            TupLabel(
              Label(label) |> Exp.fresh,
              align(inner_actual, inner_ty, exp_entry),
            )
            |> Exp.fresh
          };
        | None =>
          let inner_actual = actual_entry_ty(ctx, actual_ty, index, None);
          align(inner_actual, expected_entry, exp_entry);
        };
      switch (exp.term) {
      | Parens(inner) => Ok(align(actual_ty, expected_ty, inner))
      | Tuple(ds) =>
        let arranged =
          LabeledTuple.rearrange(
            Typ.match_tup_label, Exp.match_tup_label, tys, ds, (label, body) => {
            TupLabel(Label(label) |> Exp.fresh, body) |> Exp.fresh
          });
        let arranged =
          List.length(tys) == List.length(arranged)
            ? List.mapi(tys, ~f=(i, expected_entry) =>
                align_entry(i, expected_entry, List.nth_exn(arranged, i))
              )
            : arranged;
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
            let inner_actual =
              actual_entry_ty(ctx, actual_ty, 0, Some(label));
            Ok(
              Tuple([
                TupLabel(
                  Label(label) |> Exp.fresh,
                  align(inner_actual, inner_ty, inner_exp),
                )
                |> Exp.fresh,
              ])
              |> Exp.fresh,
            );
          | (Some((label, _)), _)
              when has_singleton_label(ctx, label, actual_ty) =>
            Ok(exp)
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
              switch (go([head, ...seen], actual_ty, inner_ty, exp)) {
              | Ok(inner) => Ok(wrap(inner))
              | Error(cycled) when Typ.equal(cycled, head) => Ok(exp)
              | Error(_) as error => error
              }
            | None => go(seen, actual_ty, inner_ty, exp) |> Result.map(~f=wrap)
            };
          | _ => Ok(exp)
          }
        | _ => Ok(exp)
        }
      };
    | _ => Ok(exp)
    };
  };
  align(actual_ty, expected_ty, exp);
};

/* Check if an elaborated expression already matches the expected labeled tuple shape. */
let rec is_aligned_exp =
        (
          ctx: Ctx.t,
          ~actual_ty: option(Typ.t)=?,
          expected_ty: Typ.t,
          exp: Exp.t,
        )
        : bool =>
  switch (Typ.term_of(MatchedTyp.head(ctx, expected_ty))) {
  | Prod(tys) =>
    switch (exp.term) {
    | Parens(_) => false
    | Tuple(ds) =>
      List.length(tys) == List.length(ds)
      && List.for_alli(tys, ~f=(i, expected_entry) => {
           let exp_entry = List.nth_exn(ds, i);
           switch (Typ.match_tup_label(expected_entry)) {
           | Some((label, inner_ty)) =>
             let inner_actual =
               actual_entry_ty(ctx, actual_ty, i, Some(label));
             switch (Exp.match_tup_label(exp_entry)) {
             | Some((label', inner_exp)) when String.equal(label, label') =>
               is_aligned_exp(ctx, ~actual_ty=?inner_actual, inner_ty, inner_exp)
             | _ => false
             };
           | None =>
             let inner_actual = actual_entry_ty(ctx, actual_ty, i, None);
             is_aligned_exp(
               ctx,
               ~actual_ty=?inner_actual,
               expected_entry,
               exp_entry,
             );
           };
         })
    | _ =>
      switch (tys) {
      | [ty] =>
        switch (Typ.match_tup_label(ty), Exp.match_tup_label(exp)) {
        | (Some((label, _)), None) =>
          has_singleton_label(ctx, label, actual_ty)
        | _ => false
        }
      | _ => false
      }
    }
  | _ => true
  };

/* Align only when the expression is not already in the expected shape. */
let align_exp_if_needed =
    (ctx: Ctx.t, ~actual_ty: option(Typ.t)=?, expected_ty: Typ.t, exp: Exp.t)
    : Exp.t =>
  is_aligned_exp(ctx, ~actual_ty?, expected_ty, exp)
    ? exp : align_exp(ctx, ~actual_ty?, expected_ty, exp);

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
