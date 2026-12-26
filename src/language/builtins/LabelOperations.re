type part('e) =
  | NoLabel('e)
  | Named(LabeledTuple.label, 'e)
  | AsItWas(TupleEntry.t('e));

let project = (~field, labels) =>
  List.map(labels, ~f=label => NoLabel(field(label)));

let select = (~field, labels) =>
  List.map(labels, ~f=label =>
    switch (label) {
    | Some(name) => Named(name, field(label))
    | None => AsItWas(Grammar.Unlabeled(field(label)))
    }
  );

let rest = entries => List.map(entries, ~f=entry => AsItWas(entry));

let omit = (names, entries) =>
  List.filter(entries, ~f=entry =>
    switch (TupleEntry.known_label_name(entry)) {
    | Some(name) => !List.mem(names, name, ~equal=String.equal)
    | None => true
    }
  )
  |> rest;

let omit_all = entries =>
  List.map(entries, ~f=entry => NoLabel(TupleEntry.value(entry)));

let value = (parts: list(part(Exp.t))): Exp.t =>
  List.map(
    parts,
    ~f=
      fun
      | NoLabel(e) => Grammar.Unlabeled(e)
      | Named(name, e) => TupleEntry.labeled(name, e)
      | AsItWas(entry) => entry,
  )
  |> Exp.to_tuple;

let type_ = (parts: list(part(Typ.t))): Typ.t => {
  let entries =
    List.map(
      parts,
      ~f=
        fun
        | NoLabel(ty) => Typ.closed_if(true, Grammar.Unlabeled(ty))
        | Named(name, ty) => Typ.labeled_entry(name, ty)
        | AsItWas(entry) => entry,
    );
  switch (entries) {
  | [Unlabeled(_) as entry] when Typ.is_open_entry(entry) =>
    Unknown(Internal) |> Typ.temp
  | []
  | [_]
  | [_, _, ..._] =>
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(Typ.get_label, entries);
    Prod(
      Typ.remove_duplicate_labels(~duplicate_labels, entries)
      |> Typ.drop_explicit_nonlabel,
    )
    |> Typ.temp;
  };
};
