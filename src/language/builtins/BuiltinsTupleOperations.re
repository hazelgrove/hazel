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
    let+ labels =
      OptUtil.traverse(
        exp => {
          let-unbox name = (Label, exp);
          Some(name);
        },
        [label, ...labels],
      );
    (tup, labels);
  | _ => None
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
        let-unbox l = (ListLit, d);
        let unboxed:
          option(list((LabeledTuple.label, list(TermBase.exp_t)))) =
          List.map(
            ~f=
              e => {
                let-unbox (name, es) = (TupleElementPivot(name), e);
                Some((name, Tuple(es) |> Exp.fresh));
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
              TupleEntry.labeled(name, Fresh.Exp.list_lit(es))
            ),
        )
        |> Option.map(~f=Exp.to_tuple);
      }),
    custom_statics: Some(GroupByLabel),
  },
  {
    name: "to_lvs",
    arg: Unknown(Internal),
    ret:
      List(
        prod_entries([
          labeled("label", string()),
          labeled("value", unknown(Internal)),
        ]),
      ),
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
      Some(IdTagged.FreshGrammar.Exp.list_lit(unpivoted_entries));
    },
    custom_statics: Some(Ctx.ToLvs),
  },
  {
    name: "from_lvs",
    arg:
      List(
        prod_entries([
          labeled("label", string()),
          labeled("value", unknown(Internal)),
        ]),
      ),
    ret: Unknown(Internal),
    imp: (e: DHExp.t) => {
      open OptUtil.Syntax;
      let-unbox (elems: list(Exp.t)) = (ListLit, e);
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

      Some(Exp.to_tuple(tuple_entries));
    },
    custom_statics: None,
  },
  {
    name: "project_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      open OptUtil.Syntax;
      let* (tup, labels) = tuple_and_labels(d);
      let entries =
        List.map(labels, ~f=l =>
          Grammar.Unlabeled(
            IdTagged.FreshGrammar.(Exp.dot(tup, Label.label(l))),
          )
        );
      Some(Exp.to_tuple(entries));
    },
    custom_statics: Some(Ctx.ProjectLabels),
  },
  {
    name: "select_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      open OptUtil.Syntax;
      let* (tup, labels) = tuple_and_labels(d);
      let entries =
        List.map(labels, ~f=l =>
          TupleEntry.labeled(
            l,
            IdTagged.FreshGrammar.(Exp.dot(tup, Label.label(l))),
          )
        );
      Some(Exp.to_tuple(entries));
    },
    custom_statics: Some(SelectLabels),
  },
  {
    name: "omit_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      open OptUtil.Syntax;
      let* (tup, labels) = tuple_and_labels(d);
      let-unbox entries = (TupleEntries, tup);
      let names = List.filter_map(entries, ~f=TupleEntry.known_label_name);
      /* An unknown label could still be filled with an omitted label, unless
         the tuple already has that label */
      List.exists(entries, ~f=TupleEntry.label_unknown)
      && List.exists(labels, ~f=label =>
           !List.mem(names, label, ~equal=String.equal)
         )
        ? None
        : Some(
            Exp.to_tuple(
              List.filter(entries, ~f=entry =>
                !
                  Option.exists(TupleEntry.known_label_name(entry), ~f=name =>
                    List.mem(labels, name, ~equal=String.equal)
                  )
              ),
            ),
          );
    },
    custom_statics: Some(OmitLabels),
  },
  {
    name: "omit_all_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox entries = (TupleEntries, d);
      let entries =
        List.map(
          ~f=entry => Grammar.Unlabeled(TupleEntry.value(entry)),
          entries,
        );
      Some(Exp.to_tuple(entries));
    },
    custom_statics: Some(OmitAllLabels),
  },
];
