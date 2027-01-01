open Util;
open Language;
open OptUtil.Syntax;

/* The boundary with statics. Read its answer at one term, before casts.
   The scope that prints the arguments must be able to read their names.
   Collect consecutive applications in source order, outermost last. */
let rec arguments = (ctx, e: Exp.t, acc) =>
  switch (e.term) {
  | TypAp(fn, args) when ImplicitQuantification.is_implicit_typap(e) =>
    let vars = Typ.free_vars(Naming.called_here(ctx, args));
    List.for_all(vars, ~f=Naming.is_free_var_readable(ctx))
      ? arguments(ctx, fn, [args, ...acc]) : [];
  | _ => acc
  };

/* Only force the printer on opening or refreshing a site. Showing the
   availability sign should never mint pieces or print a type. */
let application = (info: Info.exp) => {
  let failed =
    fun
    | Mark.TypeArgumentsNotFound(_) => true
    | _ => false;
  let site = Exp.rep_id(info.user_term);
  switch (arguments(info.ctx, info.program.program_term, [])) {
  | [] => None
  | args =>
    Option.some_if(
      !List.exists(info.marks, ~f=failed),
      () => {
        let groups =
          List.map(args, ~f=ExpToSegment.type_arguments(~ctx=info.ctx));
        List.exists(groups, ~f=List.is_empty)
          ? []
          : [
            Inserted.{
              site,
              place: (site, Right),
              text: List.concat(groups),
              origin: TypeArguments,
            },
          ];
      },
    )
  };
};

/* Match by value id, even when the expected type reordered the tuple.
   A label hole is written syntax in its own right. */
let labels = (map, site, sort, inference, entries, rep_id) =>
  switch (inference) {
  | Some(Info.MultiLabelInference({ introduced_labels: [_, ..._], _ }))
      when !List.exists(entries, ~f=TupleEntry.label_unknown) =>
    Some(
      () =>
        List.filter_map(
          entries,
          ~f=entry => {
            let* value = TupleEntry.unlabeled_value(entry);
            let id = rep_id(value);
            let+ name =
              switch (Id.Map.find(map, id)) {
              | Some(Info.InfoExp(field)) => field.inferred_label
              | Some(InfoPat(field)) => field.inferred_label
              | _ => None
              };
            Inserted.{
              site,
              place: (id, Left),
              text: ExpToSegment.label_prefix(sort, name),
              origin: ExpectedLabel,
            };
          },
        ),
    )
  | _ => None
  };

let at = (map, id) =>
  switch (Id.Map.find(map, id)) {
  | Some(
      Info.InfoExp({
        user_term: { term: Tuple(entries), _ } as e,
        label_inference,
        _,
      }),
    ) =>
    labels(map, Exp.rep_id(e), Exp, label_inference, entries, Exp.rep_id)
  | Some(
      InfoPat({
        user_term: { term: Tuple(entries), _ } as p,
        label_inference,
        _,
      }),
    ) =>
    labels(map, Pat.rep_id(p), Pat, label_inference, entries, Pat.rep_id)
  | Some(InfoExp(info)) => application(info)
  | _ => None
  };
