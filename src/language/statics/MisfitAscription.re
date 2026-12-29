/* MISFITASCRIPTION.re — where a written type keeps an ascription from fitting
   what is expected of it.

   The type's labels are held to the same rules as those of a tuple
   expression or pattern (LabeledTupleStaticsHelpers): a label that is not
   expected is marked itself, and where labels are all that is wrong, only
   they are marked. */

module Map = StaticsBase.Map;

/* What does not fit in a written type: the labels in it that are not
   expected, each with its error, and the smallest part of it that holds
   everything else that does not fit, with what that part was expected to be.
   If both are empty, the type's own statics marked all that is wrong: a label
   it repeats, or a malformed one. */
type misfits = {
  labels: list((Label.t, Mark.t)),
  part: option((Typ.t, Typ.t)),
};

/* What in the written type `ann` does not fit `ana`; None if ann fits. Steps
   into parentheses, lists, arrows, tuples whose entries go together, sums
   with the same constructors (order-insensitive) and matching argument
   presence, the arguments of an application of the type function that ana
   applies too, and `rec`, `poly` and `abs` binders (alpha-renaming ana's
   variables to ann's and binding them abstractly), while ann and ana agree in
   form and at most one of the parts within has more wrong with it than
   labels. Written-side type variables and aliases, projections, signatures,
   proof types, and forms that differ are taken whole, and so is a projector,
   but for the labels in it. ann is read as the type it stands for in statics,
   where a signature is a tuple type and an ill-kinded or unbound part, which
   has a mark of its own, is unknown. With `any_kind`, ann may be a type
   function: the callee or an argument of an application. */
let rec misfits =
        (
          ~any_kind=false,
          ~known: Typ.t => option(TypKind.t),
          ctx: Ctx.t,
          ~ann: Typ.t,
          ~ana: Typ.t,
        )
        : option(misfits) => {
  let ann_ty =
    Kinding.erase_kind_errors(~any_kind, ~known, ctx, ann)
    |> Typ.unbound_to_unknown(ctx);
  switch (Typ.meet(ctx, ann_ty, ana)) {
  | Some(_) => None
  | None =>
    let go = (ann, ana) => misfits(~known, ctx, ~ann, ~ana);
    let whole = (~labels=[], ()) => {
      labels,
      part: Some((ann, ana)),
    };
    /* The misfits of the parts within, given what does not fit in each. */
    let all = (~labels=[], parts: list(option(misfits))) => {
      let parts = List.filter_opt(parts);
      let labels = labels @ List.concat_map(parts, ~f=p => p.labels);
      switch (List.filter_map(parts, ~f=p => p.part)) {
      | [] => {
          labels,
          part: None,
        }
      | [part] => {
          labels,
          part: Some(part),
        }
      | [_, _, ..._] => whole(~labels, ())
      };
    };
    /* As `all`, but None if the parts all fit: what does not fit is how they
       are put together. */
    let within_parts = parts =>
      List.for_all(parts, ~f=Option.is_none) ? None : Some(all(parts));
    /* Argument type pairs for two sums that have the same constructor set
       (without duplicates or bad entries) and carry an argument on both
       sides or neither; None otherwise. */
    let sum_args =
        (anns: ConstructorMap.t(Typ.t), anas: ConstructorMap.t(Typ.t)) =>
      switch (
        ConstructorMap.venn_regions(
          ConstructorMap.same_constructor(Typ.equal),
          anns,
          anas,
        )
      ) {
      | (inter, [], [])
          when
            List.length(inter) == List.length(anns)
            && List.length(inter) == List.length(anas) =>
        List.fold_right(inter, ~init=Some([]), ~f=(pair, acc) =>
          switch (acc, pair) {
          | (None, _) => None
          | (
              Some(pairs),
              (
                ConstructorMap.Variant(_, _, Some(ann)),
                ConstructorMap.Variant(_, _, Some(ana)),
              ),
            ) =>
            Some([(ann, ana), ...pairs])
          | (
              Some(pairs),
              (
                ConstructorMap.Variant(_, _, None),
                ConstructorMap.Variant(_, _, None),
              ),
            ) =>
            Some(pairs)
          | (
              Some(_),
              (
                ConstructorMap.Variant(_, _, Some(_)),
                ConstructorMap.Variant(_, _, None),
              ) |
              (
                ConstructorMap.Variant(_, _, None),
                ConstructorMap.Variant(_, _, Some(_)),
              ) |
              (ConstructorMap.BadEntry(_), _) |
              (_, ConstructorMap.BadEntry(_)),
            ) =>
            None
          }
        )
      | _ => None
      };
    /* Step into the bodies of two binding forms that bind as many variables:
       ana's are renamed to ann's, whose ids are kept, all at once, as one side
       can have the other's names in another order. ann's are bound abstractly
       in ctx (as Typ.meet does, so Var(t) meets only itself). None, to mark
       the whole, if that would shadow or capture, or if a variable of ana's
       has no name in ann to be read by. */
    let shadows = name =>
      Option.is_some(Ctx.lookup_tvar(ctx, name))
      || Ctx.is_base_typ(TyVar.of_written(TyVar.written(name)));
    let under_binders =
        (~typ_kind=TypKind.Type, (ann_tp, ann_body), (ana_tp, ana_body)) => {
      let free_in_ana = (~bound, name) =>
        List.mem(Typ.free_vars(~bound, ana_body), name, ~equal=TyVar.equal);
      let readable = ((ann_b, ana_b)) =>
        switch (TPat.tyvar_of_utpat(ann_b), TPat.tyvar_of_utpat(ana_b)) {
        | (Some(ann_name), _) =>
          !shadows(ann_name)
          && !free_in_ana(~bound=TPat.tyvars_of(ana_tp), ann_name)
        | (None, Some(ana_name)) => !free_in_ana(~bound=[], ana_name)
        | (None, None) => true
        };
      switch (List.zip(TPat.binders_of(ann_tp), TPat.binders_of(ana_tp))) {
      | Ok(pairs) when List.for_all(pairs, ~f=readable) =>
        let (names, renamed) =
          List.filter_map(pairs, ~f=((ann_b, ana_b)) =>
            switch (TPat.tyvar_of_utpat(ann_b), TPat.tyvar_of_utpat(ana_b)) {
            | (Some(name), Some(_)) =>
              Some(((Var(name): Typ.term) |> Typ.temp, ana_b))
            | (None, _)
            | (_, None) => None
            }
          )
          |> List.unzip;
        misfits(
          ~any_kind,
          ~known,
          Typ.bind_binders(~typ_kind, ctx, TPat.binders_of(ann_tp)),
          ~ann=ann_body,
          ~ana=Typ.subst_many(names, renamed, ana_body),
        );
      | Ok(_)
      | Unequal_lengths => None
      };
    };
    /* Step into the callee and the arguments of an application, as only that
       of one type function can fail to fit by them. Skip any argument slot
       whose written type does not affect consistency with `ana` (such as an
       unused phantom parameter). */
    let in_application = (ann_fn, ann_arg) =>
      switch (Typ.weak_head_normalize(~apply=false, ctx, ana).term) {
      | TypParamAp(ana_fn, ana_arg)
          when
            StaticsBase.same_type_function(ctx, ann_fn, ana_fn)
            && !TypDeferral.has_deferral(ann_arg)
            && !TypDeferral.has_deferral(ana_arg) =>
        let go = (ann, ana) =>
          misfits(~any_kind=true, ~known, ctx, ~ann, ~ana);
        let ann_slots = TypDeferral.slots(ann_arg);
        let ana_slots = TypDeferral.slots(ana_arg);
        let slot_matters = (i, ann_slot) => {
          let ann_slot_ty =
            Kinding.erase_kind_errors(~any_kind=true, ~known, ctx, ann_slot)
            |> Typ.unbound_to_unknown(ctx);
          let replaced_slots =
            List.mapi(ana_slots, ~f=(j, ana_slot) =>
              j == i ? ann_slot_ty : ana_slot
            );
          let arg =
            switch (replaced_slots) {
            | [only] => only
            | slots => TypTuple(slots) |> Typ.temp
            };
          let probe = TypParamAp(ana_fn, arg) |> Typ.temp;
          Option.is_none(Typ.meet(ctx, probe, ana));
        };
        switch (
          List.map2(
            List.mapi(ann_slots, ~f=(i, s) => (i, s)),
            ana_slots,
            ~f=((i, ann_slot), ana_slot) =>
            slot_matters(i, ann_slot) ? go(ann_slot, ana_slot) : None
          )
        ) {
        | Ok(parts) => within_parts([go(ann_fn, ana_fn), ...parts])
        | Unequal_lengths => None
        };
      /* Only an application has arguments. */
      | _ => None
      };
    /* The misfits of a tuple type whose labels are not those of ana, if they
       are what is wrong with it */
    let labels_misfit = (entries: list(TupleEntry.t(Typ.t))) => {
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, entries);
      let taken = TupleEntry.take_repeated_labels(entries);
      let unexpected =
        List.concat_map(
          taken,
          ~f=
            fun
            | Unlabeled(_) => []
            | Labeled(_, l, _) =>
              LabeledTupleStaticsHelpers.check_label(
                ~expected_labels,
                ~is_repeated=false,
                l,
              )
              |> List.map(~f=mark => (l, mark)),
        );
      let (matched, tys, labels_only) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          taken,
        );
      let repeats_only =
        LabeledTupleStaticsHelpers.(
          repeats_explain_misfit(
            ctx,
            ~ana,
            ~written=List.length(entries),
            ~distinct=count_distinct(entries),
          )
        );
      let parts =
        List.map2_exn(matched, tys, ~f=((_, entry), ty) =>
          go(snd(TupleEntry.value(entry)), TupleEntry.value(ty))
        );
      if (labels_only || repeats_only) {
        Some(all(~labels=unexpected, parts));
      } else {
        let labels = all(~labels=unexpected, parts).labels;
        List.is_empty(labels) ? None : Some(whole(~labels, ()));
      };
    };
    let within =
      switch (ann.term, Typ.weak_head_normalize(ctx, ana).term) {
      | (Parens(inner), _) => go(inner, ana)
      /* A projector hides the parts of its type, so it is what holds them,
         but a label within it still has its own error. */
      | (Projector(_, inner), _) =>
        Option.map(go(inner, ana), ~f=({ labels, part }) =>
          {
            labels,
            part: Option.map(part, ~f=_ => (ann, ana)),
          }
        )
      | (List(ann), List(ana)) => go(ann, ana)
      | (Arrow(ann_in, ann_out), Arrow(ana_in, ana_out)) =>
        within_parts([go(ann_in, ana_in), go(ann_out, ana_out)])
      | (Prod(anns), Prod(anas)) when Typ.may_line_up_all(anns, anas) =>
        within_parts(
          List.map2_exn(anns, anas, ~f=(ann, ana) =>
            go(TupleEntry.value(ann), TupleEntry.value(ana))
          ),
        )
      | (Prod(anns), _) => labels_misfit(anns)
      | (Sum(anns), Sum(anas)) =>
        Option.bind(sum_args(anns, anas), ~f=pairs =>
          within_parts(List.map(pairs, ~f=((ann, ana)) => go(ann, ana)))
        )
      | (TypParamAp(ann_fn, ann_arg), _) => in_application(ann_fn, ann_arg)
      | (Rec(ann_tp, ann_body), Rec(ana_tp, ana_body)) =>
        under_binders(
          ~typ_kind=Kinding.kind_of_typ(~known, ctx, ann),
          (ann_tp, ann_body),
          (ana_tp, ana_body),
        )
      | (Poly(ann_tp, ann_body), Poly(ana_tp, ana_body))
      | (TypAbs(ann_tp, ann_body), TypAbs(ana_tp, ana_body)) =>
        under_binders((ann_tp, ann_body), (ana_tp, ana_body))
      /* Forms that differ, and written-side type variables/aliases,
         projections/extensions, signatures, and proof types, are marked
         whole. A TypTuple is only ever the arguments of an application, and
         a Deferral one of them. */
      | (
          List(_) | Arrow(_) | Sum(_) | Rec(_) | Poly(_) | Unknown(_) | Atom(_) |
          DrvQuoteTy(_) |
          Var(_) |
          TypAbs(_) |
          TypTuple(_) |
          Deferral |
          Label(_) |
          ProofOf(_) |
          ProdProjection(_) |
          ProdExtension(_) |
          Sig(_),
          _,
        ) =>
        None
      };
    Some(Option.value_or_thunk(within, ~default=() => whole()));
  };
};

let mark = (ctx: Ctx.t, ~ann: Typ.t, ~ana: Typ.t, m: Map.t): (bool, Map.t) => {
  let { labels, part } =
    misfits(~known=Map.kind_of(m), ctx, ~ann, ~ana)
    |> Option.value(
         ~default={
           labels: [],
           part: Some((ann, ana)),
         },
       );
  let m =
    List.fold(labels, ~init=m, ~f=(m, (l, mark)) =>
      StaticsBase.set_marks_label(m, l, [mark])
    );
  switch (part) {
  | None => (true, m)
  | Some(part) =>
    switch (
      List.find_map([part, (ann, ana)], ~f=((part, ana)) =>
        StaticsBase.append_mark_typ(
          m,
          part,
          [
            ExpectationMismatch({
              ana,
              syn:
                Typ.strip_wrappers(part)
                |> Kinding.erase_kind_errors(
                     ~any_kind=true,
                     ~known=Map.kind_of(m),
                     ctx,
                   ),
              written_size:
                switch (Typ.strip_wrappers(part).term) {
                | Prod(entries) => Some(List.length(entries))
                /* Only a Prod is written with entries. For any other form, one
                   added later too, the message counts the type it stands
                   for. */
                | _ => None
                },
            }),
          ],
        )
      )
    ) {
    | Some(m) => (true, m)
    | None => (false, m)
    }
  };
};
