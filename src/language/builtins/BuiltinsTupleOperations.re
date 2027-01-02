module Fresh = IdTagged.FreshGrammar;
open Fresh.Typ;
open BuiltinsUtil;
open Util;
/* Tuple builtins take a positional tuple followed by positional label literals. */
let tuple_and_labels = d => {
  open OptUtil.Syntax;
  let-unbox entries = (TupleEntries, d);
  let* args = OptUtil.traverse(TupleEntry.unlabeled_value, entries);
  switch (args) {
  | [tup, label, ...labels] =>
    /* A dot can project from a module too. Check the tuple before
       constructing any projections, including for arguments at ?. */
    let-unbox fields = (TupleEntries, tup);
    let+ labels =
      OptUtil.traverse(
        exp => {
          let-unbox name = (Label, exp);
          Some(name);
        },
        [label, ...labels],
      );
    (tup, fields, labels);
  | _ => None
  };
};

/* The projection of a label, which is there to ask for a field by */
let field_of = (tup: Exp.t, label: option(LabeledTuple.label)): Exp.t =>
  Fresh.(
    Exp.dot(
      tup,
      switch (label) {
      | Some(name) => Label.label(name)
      | None => Label.empty_hole()
      },
    )
  );

/* The pair `to_lvs` returns. A function, so each use mints its own ids. */
let lv_typ = () =>
  prod_entries([
    labeled("label", string()),
    labeled("value", unknown(Internal)),
  ]);

/* The type of a row without its field `name`, as group_by_label leaves it */
let without_field = (name: LabeledTuple.label, row: Typ.t): Typ.t => {
  let is_field = entry =>
    Option.equal(
      String.equal,
      TupleEntry.known_label_name(entry),
      Some(name),
    )
      ? Some() : None;
  let without =
    switch (Typ.tuple_type(MatchedTyp.head(Ctx.empty, row))) {
    | Entries(entries) => ListUtil.find_with_rest(is_field, entries)
    | MayBeTuple
    | NoTuple => None
    };
  switch (without) {
  | Some(((), entries)) => LabelOperations.(type_(rest(entries)))
  | None => Unknown(Internal) |> Typ.temp
  };
};

let builtins: list(BuiltinsUtil.fn) = [
  {
    name: "group_by_label",
    arg:
      Prod([
        Unlabeled(list(unknown(Internal))),
        Unlabeled(unknown(Internal)),
      ]),
    ret: Unknown(Internal),
    imp:
      binary((d: DHExp.t, lab: DHExp.t) => {
        let-unbox name = (Label, lab);
        let-unbox (l, row) = (ListLit, d);
        let group = without_field(name, row);
        let unboxed:
          option(list((LabeledTuple.label, list(TermBase.exp_t)))) =
          List.map(
            ~f=
              e => {
                let-unbox (name, es) = (TupleElementPivot(name), e);
                Some((name, LabelOperations.(value(rest(es)))));
              },
            l,
          )
          |> Option.all
          |> Option.map(~f=List.rev)  // We have to reverse because ListUtil.group_by
          |> Option.map(~f=ListUtil.group_by(fst))
          |> Option.map(
               ~f=List.map(~f=Tuple2.map_snd(~f=List.map(~f=snd))),
             );
        Option.map(
          unboxed,
          ~f=
            List.map(~f=((name: string, es)) =>
              TupleEntry.labeled(name, Fresh.Exp.list_lit(~ty=group, es))
            ),
        )
        |> Option.map(~f=Exp.to_tuple);
      }),
    custom_statics: Some(GroupByLabel),
  },
  {
    name: "to_lvs",
    arg: Unknown(Internal),
    ret: List(lv_typ()),
    imp: (e: DHExp.t) => {
      open OptUtil.Syntax;
      let-unbox entries = (TupleEntries, e);
      let* entries =
        OptUtil.traverse(
          entry =>
            switch (TupleEntry.label_status(entry)) {
            | Named(name) => Some((name, TupleEntry.value(entry)))
            | NoLabel
            | UnknownLabel => None
            },
          entries,
        );
      let unpivoted_entries =
        List.map(entries, ~f=((name, e)) =>
          IdTagged.FreshGrammar.(
            Exp.(
              tuple_entries([
                TupleEntry.labeled("label", string(name)),
                TupleEntry.labeled("value", e),
              ])
            )
          )
        );
      Some(
        IdTagged.FreshGrammar.Exp.list_lit(~ty=lv_typ(), unpivoted_entries),
      );
    },
    custom_statics: Some(Ctx.ToLvs),
  },
  {
    name: "from_lvs",
    arg: List(lv_typ()),
    ret: Unknown(Internal),
    imp: (e: DHExp.t) => {
      open OptUtil.Syntax;
      let-unbox (elems: list(Exp.t), _) = (ListLit, e);
      let* tuple_entries =
        OptUtil.traverse(
          elem => {
            let-unbox entries = (TupleEntries, elem);
            let tuple_parts =
              List.map(
                entries,
                ~f=entry => {
                  let label = TupleEntry.label_status(entry);
                  let v = TupleEntry.value(entry);
                  switch (label) {
                  /* It may be under a cast to String. */
                  | Named("label") => (label, DHExp.strip_ascriptions(v))
                  | Named(_)
                  | NoLabel
                  | UnknownLabel => (label, v)
                  };
                },
              );

            let entry = (label: TermBase.label_term, v) =>
              Grammar.Labeled(
                IdTagged.IdTag.fresh(),
                IdTagged.fresh(label),
                v,
              );
            switch (tuple_parts) {
            | [
                (Named("label"), { term: Atom(String(s)), _ }),
                (Named("value"), v),
              ] =>
              Some(entry(Label(s), v))
            | [
                (Named("label"), { term: EmptyHole, _ }),
                (Named("value"), v),
              ] =>
              Some(entry(EmptyHole, v))
            /* A label that is not (yet) a string literal leaves the call
               indeterminate rather than guessing a label */
            | _ => None
            };
          },
          elems,
        );

      /* No tuple has a label twice. Mark the call with the first repeated
         label, in the same way as the other partial builtins. */
      let rec first_duplicate = seen =>
        fun
        | [] => None
        | [entry, ...rest] =>
          switch (TupleEntry.known_label_name(entry)) {
          | Some(name) when Set.mem(seen, name) => Some(name)
          | Some(name) => first_duplicate(Set.add(seen, name), rest)
          | None => first_duplicate(seen, rest)
          };
      switch (first_duplicate(String.Set.empty, tuple_entries)) {
      | Some(label) =>
        undefined_call(
          "from_lvs",
          e,
          InvalidOperationError.DuplicateLabel(label),
        )
      | None => Some(Exp.to_tuple(tuple_entries))
      };
    },
    custom_statics: None,
  },
  {
    name: "project_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      open OptUtil.Syntax;
      let+ (tup, _, labels) = tuple_and_labels(d);
      LabelOperations.(
        value(
          project(~field=field_of(tup), List.map(labels, ~f=Option.some)),
        )
      );
    },
    custom_statics: Some(Ctx.ProjectLabels),
  },
  {
    name: "select_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      open OptUtil.Syntax;
      let+ (tup, _, labels) = tuple_and_labels(d);
      LabelOperations.(
        value(
          select(~field=field_of(tup), List.map(labels, ~f=Option.some)),
        )
      );
    },
    custom_statics: Some(SelectLabels),
  },
  {
    name: "omit_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      open OptUtil.Syntax;
      let* (_, entries, labels) = tuple_and_labels(d);
      let names = List.filter_map(entries, ~f=TupleEntry.known_label_name);
      /* An unknown label could still be filled with an omitted label, unless
         the tuple already has that label */
      List.exists(entries, ~f=TupleEntry.label_unknown)
      && List.exists(labels, ~f=label =>
           !List.mem(names, label, ~equal=String.equal)
         )
        ? None : Some(LabelOperations.(value(omit(labels, entries))));
    },
    custom_statics: Some(OmitLabels),
  },
  {
    name: "omit_all_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox entries = (TupleEntries, d);
      Some(LabelOperations.(value(omit_all(entries))));
    },
    custom_statics: Some(OmitAllLabels),
  },
];
