module Fresh = IdTagged.FreshGrammar;
open Fresh.Typ;
open BuiltinsUtil;
open Util;
let builtins: list(BuiltinsUtil.fn) = [
  {
    name: Var.of_literal("group_by_label"),
    arg:
      Prod([
        Unlabeled(list(unknown(Internal))),
        Unlabeled(unknown(Internal)),
      ]),
    ret: Unknown(Internal),
    imp:
      binary((d: DHExp.t, lab: DHExp.t) => {
        switch (lab.term) {
        | LabelLit(name) =>
          let-unbox l = (ListLit, d);
          let unboxed:
            option(list((LabeledTuple.label, list(TermBase.Exp.t)))) =
            List.map(
              ~f=
                e => {
                  let-unbox (name, es) = (TupleElementPivot(name), e);
                  Some((name, Tuple(es) |> Exp.fresh));
                },
              l,
            )
            |> Util.OptUtil.sequence
            |> Option.map(~f=List.rev)  // We have to reverse because ListUtil.group_by
            |> Option.map(~f=ListUtil.group_by(fst))
            |> Option.map(
                 ~f=List.map(~f=PairUtil.map_snd(List.map(~f=snd))),
               );
          Option.map(
            unboxed,
            ~f=
              List.map(~f=((name: LabelName.t, es)) =>
                TupleEntry.labeled(name, Fresh.Exp.list_lit(es))
              ),
          )
          |> Option.map(~f=Exp.to_tuple);

        | _ => None
        }
      }),
    custom_statics: Some(GroupByLabel),
  },
  {
    name: Var.of_literal("to_lvs"),
    arg: Unknown(Internal),
    ret:
      List(
        prod_entries([
          labeled(LabelName.of_literal("label"), string()),
          labeled(LabelName.of_literal("value"), unknown(Internal)),
        ]),
      ),
    imp: (e: DHExp.t) => {
      open OptUtil.Syntax;
      let-unbox entries:
        list((option(LabelName.t), Grammar.exp_t(IdTag.internal))) = (
        LabeledTupleEntries,
        e,
      );
      let* entries: list((LabelName.t, Grammar.exp_t(IdTag.internal))) =
        OptUtil.traverse(
          fun
          | (Some(name), e) => Some((name, e))
          | _ => None,
          entries,
        );
      let unpivoted_entries =
        List.map(entries, ~f=((name, e)) =>
          IdTagged.FreshGrammar.(
            Exp.(
              tuple_entries([
                TupleEntry.labeled(
                  LabelName.of_literal("label"),
                  string(LabelName.to_string(name)),
                ),
                TupleEntry.labeled(LabelName.of_literal("value"), e),
              ])
            )
          )
        );
      Some(IdTagged.FreshGrammar.Exp.list_lit(unpivoted_entries));
    },
    custom_statics: Some(Ctx.ToLvs),
  },
  {
    name: Var.of_literal("from_lvs"),
    arg:
      List(
        prod_entries([
          labeled(LabelName.of_literal("label"), string()),
          labeled(LabelName.of_literal("value"), unknown(Internal)),
        ]),
      ),
    ret: Unknown(Internal),
    imp: (e: DHExp.t) => {
      open OptUtil.Syntax;
      let-unbox elems: list(Exp.t) = (ListLit, e);
      let* tuple_entries =
        OptUtil.traverse(
          elem => {
            let-unbox tuple_parts = (LabeledTupleEntries, elem);

            let entry = (label: TermBase.Label.term, v) =>
              Grammar.Labeled(
                IdTag.Internal.temp(),
                IdTagged.Internal.fresh(label),
                v,
              );
            switch (
              List.map(tuple_parts, ~f=((l, v)) =>
                (Option.map(l, ~f=LabelName.to_string), v)
              )
            ) {
            | [
                (Some("label"), {term: Atom(String(s)), _} as label),
                (Some("value"), v),
              ] =>
              switch (LabelName.of_string(s)) {
              | Some(name) => Some(entry(Label(name), v))
              | None => Some(entry(MultiHole([Exp(label)]), v))
              }
            | [(Some("label"), {term: EmptyHole, _}), (Some("value"), v)] =>
              Some(entry(EmptyHole, v))
            | [(Some("label"), bad_label), (Some("value"), v)] =>
              Some(entry(MultiHole([Exp(bad_label)]), v))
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
    name: Var.of_literal("project_labels"),
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox args = (LabeledTupleEntries, d);
      switch (args) {
      | [] // No argument indet
      | [_] => None // Singleton labeled tuple indet
      | [(Some(_), _), ..._] => None // First element is labeled
      | [(None, tup), ...labels] =>
        let labs =
          List.map(
            ~f=
              ((arg_l, exp)) => {
                switch (arg_l) {
                | Some(_) => None
                | None =>
                  let-unbox label = (Label, exp);
                  Some(label); // We should never have a None here
                }
              },
            labels,
          );
        let labels = OptUtil.sequence(labs);
        switch (labels) {
        | Some(labels: list(LabelName.t)) =>
          let entries =
            List.map(labels, ~f=(l: LabelName.t) =>
              Grammar.Unlabeled(
                IdTagged.FreshGrammar.(Exp.dot(tup, Label.label(l))),
              )
            );
          Some(Exp.to_tuple(entries));
        | None => None
        };
      };
    },
    custom_statics: Some(Ctx.ProjectLabels),
  },
  {
    name: Var.of_literal("select_labels"),
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox args = (LabeledTupleEntries, d);
      switch (args) {
      | [] // No argument indet
      | [_] => None // Singleton labeled tuple indet
      | [(Some(_), _), ..._] => None // First element is labeled
      | [(None, tup), ...labels] =>
        let labs =
          List.map(
            ~f=
              ((arg_l, exp)) => {
                switch (arg_l) {
                | Some(_) => None
                | None =>
                  let-unbox label = (Label, exp);
                  Some(label); // We should never have a None here
                }
              },
            labels,
          );
        let labels = OptUtil.sequence(labs);
        switch (labels) {
        | Some(labels: list(LabelName.t)) =>
          let entries =
            List.map(labels, ~f=l =>
              TupleEntry.labeled(
                l,
                IdTagged.FreshGrammar.(Exp.dot(tup, Label.label(l))),
              )
            );
          Some(Exp.to_tuple(entries));
        | None => None
        };
      };
    },
    custom_statics: Some(SelectLabels),
  },
  {
    name: Var.of_literal("omit_labels"),
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox args = (LabeledTupleEntries, d);
      switch (args) {
      | [] // No argument indet
      | [_] => None // Singleton labeled tuple indet
      | [(Some(_), _), ..._] => None // First element is labeled
      | [(None, tup), ...labels] =>
        let labs =
          List.map(
            ~f=
              ((arg_l, exp)) => {
                switch (arg_l) {
                | Some(_) => None
                | None =>
                  let-unbox label = (Label, exp);
                  Some(label); // We should never have a None here
                }
              },
            labels,
          );
        let labels = OptUtil.sequence(labs);
        module LabelSet = Stdlib.Set.Make(LabelName);
        switch (labels) {
        | Some(labels: list(LabelName.t)) =>
          let labels_set = LabelSet.of_list(labels);
          let-unbox entries = (LabeledTupleEntries, tup);
          let entries =
            List.filter_map(entries, ~f=((l, e)) => {
              switch (l) {
              | Some(l) =>
                if (LabelSet.mem(l, labels_set)) {
                  None;
                } else {
                  Some(TupleEntry.labeled(l, e));
                }
              | None => Some(Grammar.Unlabeled(e))
              }
            });
          Some(Exp.to_tuple(entries));
        | None => None
        };
      };
    },
    custom_statics: Some(OmitLabels),
  },
  {
    name: Var.of_literal("omit_all_labels"),
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox entries = (LabeledTupleEntries, d);
      let entries = List.map(~f=((_, e)) => Grammar.Unlabeled(e), entries);
      Some(Exp.to_tuple(entries));
    },
    custom_statics: Some(OmitAllLabels),
  },
];
