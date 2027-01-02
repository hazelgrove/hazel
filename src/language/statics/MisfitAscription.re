/* MISFITASCRIPTION.re — where a written type keeps an ascription from fitting
   what is expected of it.

   The type's labels are held to the same rules as those of a tuple
   expression or pattern (LabeledTupleStaticsHelpers): a label that is not
   expected is marked itself, and where labels are all that is wrong, only
   they are marked. */

module Map = StaticsBase.Map;

/* What does not fit in a written type: the labels in it that are not
   expected, each with its error, and the smallest part of it that holds
   everything else that does not fit, with what that part was expected to be
   and the context the part is written in, where the binders around it are
   bound.
   If both are empty, the type's own statics marked all that is wrong: a label
   it repeats, or a malformed one. */
type misfits = {
  labels: list((Label.t, Mark.t)),
  part: option((Ctx.t, Typ.t, Typ.t)),
};

/* What in the written type `ann` does not fit `ana`; None if ann fits. Steps
   into parentheses, lists, arrows, tuples whose entries go together, sums
   with the same constructors (order-insensitive) and matching argument
   presence, the arguments of an application of the type function that ana
   applies too, and `rec`, `poly` and `abs` binders (alpha-renaming ana's
   variables to ann's and binding them abstractly), while ann and ana agree in
   form and at most one of the parts within has more wrong with it than
   labels. Written-side type variables and aliases, projections, signatures,
   and forms that differ are taken whole, and so is a projector,
   but for the labels in it. ann is read as the type it stands for in statics,
   where an ill-kinded or unbound part, which has a mark of its own, is
   unknown. With `any_kind`, ann may be a type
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
  let ann_ty = TypeDecl.read(~any_kind, ~known, ctx, ann);
  switch (Typ.meet(ctx, ann_ty, ana)) {
  | Some(_) => None
  | None =>
    let go = (ann, ana) => misfits(~known, ctx, ~ann, ~ana);
    let whole = (~labels=[], ()) => {
      labels,
      part: Some((ctx, ann, ana)),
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
       of one type function can fail to fit by them. */
    let in_application = ann => {
      let (ann_fn, ann_args) = Typ.head_and_args(ann);
      let owner = TypeDecl.read(~any_kind=true, ctx, ann_fn);
      switch (Typ.called_by_family(ctx, ~owner, ana)) {
      | Some(ana_args)
          when !List.exists(ann_args @ ana_args, ~f=TypDeferral.has_deferral) =>
        let go = (ann, ana) =>
          misfits(~any_kind=true, ~known, ctx, ~ann, ~ana);
        let slots = List.concat_map(~f=TypDeferral.slots);
        switch (List.map2(slots(ann_args), slots(ana_args), ~f=go)) {
        | Ok(parts) => within_parts([go(ann_fn, owner), ...parts])
        | Unequal_lengths => None
        };
      | Some(_)
      | None => None
      };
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
      switch (ann.term, Typ.head(ctx, ana).term) {
      | (Parens(inner), _) => go(inner, ana)
      /* A projector hides the parts of its type, so it is what holds them,
         but a label within it still has its own error. */
      | (Projector(_, inner), _) =>
        Option.map(go(inner, ana), ~f=({ labels, part }) =>
          {
            labels,
            part: Option.map(part, ~f=_ => (ctx, ann, ana)),
          }
        )
      | (List(ann), List(ana)) => go(ann, ana)
      | (Arrow(ann_in, ann_out), Arrow(ana_in, ana_out)) =>
        let under_argument =
            (~ana_x, (ann_x, ann_node, ann_input), ana_input) => {
          let shadows_val =
            Option.is_some(Ctx.lookup_var(ctx, TyVar.written(ann_x)));
          let free_in_ana =
            Typ.free_vars(~bound=Option.to_list(ana_x), ana_out)
            |> List.exists(~f=v =>
                 String.equal(TyVar.written(v), TyVar.written(ann_x))
               );
          if (shadows_val || free_in_ana) {
            None;
          } else {
            let ann_input_ty = TypeDecl.read(~known, ctx, ann_input);
            let inner =
              Typ.under_argument(ctx, ann_x, ann_node, ann_input_ty);
            let ana_out =
              Option.value_map(ana_x, ~default=ana_out, ~f=ana_x =>
                Typ.subst(
                  Typ.temp(Var(ann_x)),
                  TPat.temp(Var(ana_x)),
                  ana_out,
                )
              );
            within_parts([
              go(ann_input, ana_input),
              misfits(~known, inner, ~ann=ann_out, ~ana=ana_out),
            ]);
          };
        };
        switch (TypWalk.parameter(ann_in), TypWalk.parameter(ana_in)) {
        | (None, None) =>
          within_parts([go(ann_in, ana_in), go(ann_out, ana_out)])
        | (Some(ann_p), Some((ana_x, _, ana_input))) =>
          under_argument(~ana_x=Some(ana_x), ann_p, ana_input)
        | (Some(ann_p), None) => under_argument(~ana_x=None, ann_p, ana_in)
        | (None, Some((ana_x, _, ana_input))) =>
          if (List.mem(Typ.free_vars(ana_out), ana_x, ~equal=TyVar.equal)) {
            None;
          } else {
            within_parts([go(ann_in, ana_input), go(ann_out, ana_out)]);
          }
        };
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
      | (TypParamAp(_), _) => in_application(ann)
      /* As ana writes it, if it is a recursive type too. */
      | (Rec(ann_tp, ann_body), _) =>
        let written =
          List.find_map([ana, ...Typ.calls(ctx, ana)], ~f=ty =>
            switch (Typ.strip_wrappers(ty).term) {
            | Rec(tp, body) => Some((tp, body))
            /* No other form is a recursive type. */
            | _ => None
            }
          );
        switch (written) {
        | Some((ana_tp, ana_body)) =>
          under_binders(
            ~typ_kind=Kinding.kind_of_typ(~known, ctx, ann_ty),
            (ann_tp, ann_body),
            (ana_tp, ana_body),
          )
        | None => None
        };
      | (Poly(ann_tp, ann_body), Poly(ana_tp, ana_body))
      | (TypAbs(ann_tp, ann_body), TypAbs(ana_tp, ana_body)) =>
        under_binders((ann_tp, ann_body), (ana_tp, ana_body))
      /* Forms that differ, and written-side type variables/aliases,
         projections/extensions, and signatures are marked
         whole. A TypTuple is only ever the arguments of an application, and
         a Deferral one of them. */
      | (
          List(_) | Arrow(_) | Sum(_) | Poly(_) | Unknown(_) | Atom(_) |
          DrvQuoteTy(_) |
          Var(_) |
          TypAbs(_) |
          TypTuple(_) |
          Deferral |
          Label(_) |
          Path(_) |
          ProdProjection(_) |
          ProdExtension(_) |
          TypeMember(_) |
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
           part: Some((ctx, ann, ana)),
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
      List.find_map([part, (ctx, ann, ana)], ~f=((ctx, part, ana)) =>
        StaticsBase.append_mark_typ(
          m,
          part,
          [
            ExpectationMismatch({
              is_undecided: false,
              ana,
              syn:
                Typ.strip_wrappers(part)
                |> TypeDecl.annotation(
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
