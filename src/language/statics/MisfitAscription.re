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
   presence, and `rec`/`poly` (`forall`) binders (alpha-renaming ana's binder
   to ann's and binding it abstractly), while ann and ana agree in form and at
   most one of the parts within has more wrong with it than labels.
   Written-side type variables and aliases, projections, signatures, proof
   types, and forms that differ are taken whole (type application should be
   added with #2254), and so is a projector, but for the labels in it.
   Signatures in ann are read as the types they stand for. */
let rec misfits = (ctx: Ctx.t, ~ann: Typ.t, ~ana: Typ.t): option(misfits) =>
  switch (Typ.meet(ctx, Typ.desugar_sig(ctx, ann), ana)) {
  | Some(_) => None
  | None =>
    let go = (ann, ana) => misfits(ctx, ~ann, ~ana);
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
    /* Step into the bodies of matching `Rec` or `Poly` binders: alpha-rename
       ana's binder to ann's (keeping ann's ids intact), bind it abstractly
       in ctx (as Typ.meet does, so Var(t) meets only itself), and recurse.
       Returns None (mark whole) if renaming would shadow or capture. */
    let shadows = name =>
      Option.is_some(Ctx.lookup_tvar(ctx, name))
      || Ctx.is_base_typ(TyVar.of_written(TyVar.written(name)));
    let under_binder = (ann_tp, ann_body, ana_tp, ana_body) =>
      switch (TPat.tyvar_of_utpat(ann_tp), TPat.tyvar_of_utpat(ana_tp)) {
      | (Some(ann_name), Some(ana_name)) =>
        if (shadows(ann_name)) {
          None;
        } else if (TyVar.equal(ann_name, ana_name)) {
          let ctx = Typ.bind_named(ctx, ~name=ann_name, ann_tp, Abstract);
          misfits(ctx, ~ann=ann_body, ~ana=ana_body);
        } else if (List.mem(
                     Typ.free_vars(~bound=[ana_name], ana_body),
                     ann_name,
                     ~equal=TyVar.equal,
                   )) {
          None;
        } else {
          let ana_body =
            Typ.subst(Typ.temp(Var(ann_name)), ana_tp, ana_body);
          let ctx = Typ.bind_named(ctx, ~name=ann_name, ann_tp, Abstract);
          misfits(ctx, ~ann=ann_body, ~ana=ana_body);
        }
      | (Some(ann_name), None) =>
        if (shadows(ann_name)
            || List.mem(
                 Typ.free_vars(ana_body),
                 ann_name,
                 ~equal=TyVar.equal,
               )) {
          None;
        } else {
          let ctx = Typ.bind_named(ctx, ~name=ann_name, ann_tp, Abstract);
          misfits(ctx, ~ann=ann_body, ~ana=ana_body);
        }
      | (None, Some(ana_name)) =>
        if (List.mem(Typ.free_vars(ana_body), ana_name, ~equal=TyVar.equal)) {
          None;
        } else {
          misfits(ctx, ~ann=ann_body, ~ana=ana_body);
        }
      | (None, None) => misfits(ctx, ~ann=ann_body, ~ana=ana_body)
      };
    /* The misfits of a tuple type whose labels are not those of ana, if they
       are what is wrong with it */
    let labels_misfit = (entries: list(TupleEntry.t(Typ.t))) => {
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, entries);
      let unexpected =
        List.concat_map(
          entries,
          ~f=
            fun
            | Unlabeled(_) => []
            | Labeled(_, l, _) =>
              LabeledTupleStaticsHelpers.check_label(
                ~expected_labels,
                /* marked by the type's own statics */
                ~repeated=[],
                l,
              )
              |> List.map(~f=mark => (l, mark)),
        );
      let (matched, tys, labels_only) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          entries,
        );
      let repeats_only =
        LabeledTupleStaticsHelpers.(
          repeats_explain_misfit(
            ctx,
            ~ana,
            ~written=List.length(entries),
            ~distinct=
              List.length(entries) - List.length(repeated_labels(entries)),
          )
        );
      let parts =
        List.map2_exn(matched, tys, ~f=((_, entry), ty) =>
          go(TupleEntry.value(entry), TupleEntry.value(ty))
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
      | (Prod(anns), Prod(anas))
          when
            List.length(anns) == List.length(anas)
            && List.for_all2_exn(anns, anas, ~f=Typ.may_line_up) =>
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
      | (Rec(ann_tp, ann_body), Rec(ana_tp, ana_body))
      | (Poly(ann_tp, ann_body), Poly(ana_tp, ana_body)) =>
        under_binder(ann_tp, ann_body, ana_tp, ana_body)
      /* Forms that differ, and written-side type variables/aliases,
         projections/extensions, signatures, and proof types, are marked
         whole. Type application should be added with #2254. */
      | (
          List(_) | Arrow(_) | Sum(_) | Rec(_) | Poly(_) | Unknown(_) | Atom(_) |
          DrvQuoteTy(_) |
          Var(_) |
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

let mark = (ctx: Ctx.t, ~ann: Typ.t, ~ana: Typ.t, m: Map.t): (bool, Map.t) => {
  let { labels, part } =
    misfits(ctx, ~ann, ~ana)
    |> Option.value(
         ~default={
           labels: [],
           part: Some((ann, ana)),
         },
       );
  /* One error per label: a repeated label that is not expected either is
     marked for that only, as in a tuple (check_label). */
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
              syn: Typ.strip_wrappers(part) |> Typ.desugar_sig(ctx),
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
