module Fresh = IdTagged.FreshGrammar;
open Fresh.Typ;
open BuiltinsUtil;
open Util;

let label_args = labels =>
  OptUtil.traverse(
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

/* The pair `to_lvs` returns. A function, so each use mints its own ids. */
let lv_typ = () =>
  prod([
    tup_label(label("label"), string()),
    tup_label(label("value"), unknown(Internal)),
  ]);

let builtins: list(BuiltinsUtil.fn) = [
  {
    name: "group_by_label",
    arg: Prod([list(unknown(Internal)), unknown(Internal)]),
    ret: Unknown(Internal),
    imp:
      binary((d: DHExp.t, lab: DHExp.t) => {
        switch (lab.term) {
        | Label(name) =>
          let-unbox (l, ty) = (ListLit, d);
          /* A group's entries are the list's without the label. */
          let group_ty =
            MatchedTyp.entries(Ctx.empty, ty)
            |> Option.map(~f=tys =>
                 Typ.to_product(
                   List.filter(tys, ~f=ty =>
                     switch (Typ.match_tup_label(ty)) {
                     | Some((l, _)) => !String.equal(l, name)
                     | None => true
                     }
                   ),
                 )
               )
            |> Option.value(~default=Unknown(Internal) |> Typ.temp);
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
            ~f=
              List.map(~f=((name: string, es)) =>
                Fresh.Exp.(
                  tup_label(label(name), list_lit(~ty=group_ty, es))
                )
              ),
            unboxed,
          )
          |> Option.map(~f=Exp.to_tuple);

        | _ => None
        }
      }),
    custom_statics: Some(GroupByLabel),
  },
  {
    name: "to_lvs",
    arg: Unknown(Internal),
    ret: List(lv_typ()),
    imp: (e: DHExp.t) => {
      open OptUtil.Syntax;
      let-unbox (entries:
        list((option(string), Grammar.exp_t(IdTagged.IdTag.t)))) = (
        LabeledTupleEntries,
        e,
      );
      let* (entries: list((string, Grammar.exp_t(IdTagged.IdTag.t)))) =
        OptUtil.traverse(
          fun
          | (Some(name), e) => Some((name, e))
          | _ => None,
          entries,
        );
      let unpivoted_entries =
        List.map(
          ~f=
            ((name, e)) =>
              IdTagged.FreshGrammar.(
                Exp.(
                  tuple([
                    tup_label(label("label"), string(name)),
                    tup_label(label("value"), e),
                  ])
                )
              ),
          entries,
        );
      Some(
        IdTagged.FreshGrammar.Exp.list_lit(~ty=lv_typ(), unpivoted_entries),
      );
    },
    custom_statics: Some(Ctx.ToLvs),
  },
  {
    name: "from_lvs",
    arg:
      List(
        prod([
          tup_label(label("label"), string()),
          tup_label(label("value"), unknown(Internal)),
        ]),
      ),
    ret: Unknown(Internal),
    imp: (e: DHExp.t) => {
      open OptUtil.Syntax;
      let-unbox (elems: list(Exp.t), _) = (ListLit, e);
      let* tuple_entries =
        OptUtil.traverse(
          elem => {
            let-unbox tuple_parts = (LabeledTupleEntries, elem);

            switch (tuple_parts) {
            | [
                (Some("label"), { term: Atom(String(s)), _ }),
                (Some("value"), v),
              ] =>
              Some((Label(s) |> Exp.temp, v))
            | [
                (Some("label"), { term: EmptyHole, _ }),
                (Some("value"), v),
              ] =>
              Some((EmptyHole |> Exp.temp, v))
            | [(Some("label"), bad_label), (Some("value"), v)] =>
              Some((MultiHole([Exp(bad_label)]) |> Exp.temp, v))
            | _ => None
            };
          },
          elems,
        );

      let tuple_entries =
        List.map(
          ~f=((e1, e2)) => {TupLabel(e1, e2) |> Exp.temp},
          tuple_entries,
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
      let-unbox args = (LabeledTupleEntries, d);
      switch (args) {
      | [] // No argument indet
      | [_] => None // Singleton labeled tuple indet
      | [(Some(_), _), ..._] => None // First element is labeled
      | [(None, tup), ...labels] =>
        label_args(labels)
        |> Option.map(~f=labels =>
             List.map(
               ~f=
                 (l: string) =>
                   IdTagged.FreshGrammar.Exp.(dot(tup, label(l))),
               labels,
             )
             |> Exp.to_tuple
           )
      };
    },
    custom_statics: Some(Ctx.ProjectLabels),
  },
  {
    name: "select_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox args = (LabeledTupleEntries, d);
      switch (args) {
      | [] // No argument indet
      | [_] => None // Singleton labeled tuple indet
      | [(Some(_), _), ..._] => None // First element is labeled
      | [(None, tup), ...labels] =>
        label_args(labels)
        |> Option.map(~f=labels =>
             List.map(
               ~f=
                 l =>
                   IdTagged.FreshGrammar.Exp.(
                     tup_label(label(l), dot(tup, label(l)))
                   ),
               labels,
             )
             |> Exp.to_tuple
           )
      };
    },
    custom_statics: Some(SelectLabels),
  },
  {
    name: "omit_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox args = (LabeledTupleEntries, d);
      switch (args) {
      | [] // No argument indet
      | [_] => None // Singleton labeled tuple indet
      | [(Some(_), _), ..._] => None // First element is labeled
      | [(None, tup), ...labels] =>
        open IdTagged.FreshGrammar.Exp;
        open OptUtil.Syntax;
        let* labels = label_args(labels);
        let labels_set = String.Set.of_list(labels);
        let-unbox entries = (LabeledTupleEntries, tup);
        let entries =
          List.filter_map(
            ~f=
              ((l, e)) => {
                switch (l) {
                | Some(l) =>
                  if (Set.mem(labels_set, l)) {
                    None;
                  } else {
                    Some(tup_label(label(l), e));
                  }
                | None => Some(e)
                }
              },
            entries,
          );
        Some(Exp.to_tuple(entries));
      };
    },
    custom_statics: Some(OmitLabels),
  },
  {
    name: "omit_all_labels",
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox entries = (LabeledTupleEntries, d);
      let entries = List.filter_map(~f=((_, e)) => Some(e), entries);
      Some(Exp.to_tuple(entries));
    },
    custom_statics: Some(OmitAllLabels),
  },
];
