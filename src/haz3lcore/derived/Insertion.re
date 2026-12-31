open Util;
open Language;
open OptUtil.Syntax;

/* The boundary with statics. Read its answer at one term, before casts.
   Consecutive implicit applications are nested, outermost last in source. */
let arguments = (info: Info.exp) => {
  let site = Exp.rep_id(info.user_term);
  let rec collect = (e: Exp.t, acc) =>
    switch (e.term) {
    | TypAp(fn, args) when ImplicitQuantification.is_implicit_typap(e) =>
      let printed = ExpToSegment.type_arguments(~ctx=info.ctx, args);
      List.is_empty(printed) ? [] : collect(fn, printed @ acc);
    | _ => acc
    };
  switch (collect(info.program.program_term, [])) {
  | [] => []
  | text => [
      Inserted.{
        site,
        place: (site, Right),
        text,
        origin: TypeArguments,
      },
    ]
  };
};

/* Match by value id, even when the expected type reordered the tuple. */
let labels = (map, info: Info.exp) =>
  switch (info.user_term.term, info.label_inference) {
  | (
      Tuple(entries),
      Some(MultiLabelInference({ introduced_labels: [_, ..._], _ })),
    )
      when !List.exists(entries, ~f=TupleEntry.label_unknown) =>
    let site = Exp.rep_id(info.user_term);
    List.filter_map(
      entries,
      ~f=entry => {
        let* value = TupleEntry.unlabeled_value(entry);
        let id = Exp.rep_id(value);
        let* field = Statics.Map.lookup_exp(id, map);
        let+ name = field.inferred_label;
        Inserted.{
          site,
          place: (id, Left),
          text: ExpToSegment.label_prefix(name),
          origin: ExpectedLabel,
        };
      },
    );
  | _ => []
  };

let at = (map, id) =>
  switch (Statics.Map.lookup_exp(id, map)) {
  | Some(info) => arguments(info) @ labels(map, info)
  | None => []
  };
