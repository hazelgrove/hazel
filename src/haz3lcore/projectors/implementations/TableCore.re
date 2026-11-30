open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* TableCore: Shared table rendering utilities for TableProj and TableRenderer */

/* --- Cell Rendering --- */

let max_column_length = 12;

let value_view = (utility: utility, view_seg, exp) => {
  let (seg, _length) =
    ProbeUtil.abbreviated_seg_of(utility, max_column_length, exp);

  Node.div(~attrs=[Attr.classes(["value"])], [view_seg(Sort.Exp, seg)]);
};

/* --- Table Assembly --- */

let row_cells = (utility: utility, view_seg, row: list(Exp.t)): list(Node.t) =>
  List.map(~f=e => Node.td([value_view(utility, view_seg, e)]), row);

let table_view =
    (~header_cells: list(Node.t), ~rows: list(list(Node.t))): Node.t =>
  Node.table(
    ~attrs=[Attr.classes(["table"])],
    [
      Node.thead([Node.tr(header_cells)]),
      Node.tbody(List.map(~f=r => Node.tr(r), rows)),
    ],
  );

/* --- Table Parsing --- */

type table_data = (list(option(LabelName.t)), list(list(Exp.t)));

let extract_entry =
    (entry: TupleEntry.t(Exp.t)): option((option(LabelName.t), Exp.t)) =>
  switch (entry) {
  | Labeled(_, {term: Label(l), _}, v) => Some((Some(l), v))
  | Labeled(_, {term: EmptyHole, _}, v) => Some((None, v))
  | Labeled(_, {term: Invalid(_) | MultiHole(_) | ExplicitNonlabel, _}, _)
  | Unlabeled(_) => None
  };

/* Peel Parens and push outer Asc wrappers into the tuple so labeled
 * entries surface in their normal shape. Revisit if elaboration changes
 * how it adds ascriptions to list rows. */
let rec normalize_row = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Parens(inner) => normalize_row(inner)
  | Asc(_, _) =>
    let stepped = Ascriptions.transition_multiple(e);
    phys_equal(stepped, e) ? e : normalize_row(stepped);
  | _ => e
  };

let parse_table = (exp: Exp.t): option(table_data) =>
  switch (exp.term) {
  | ListLit(es) =>
    let data =
      List.map(
        ~f=
          (e: Exp.t) =>
            switch (normalize_row(e).term) {
            | Tuple(ds) =>
              OptUtil.traverse(extract_entry, ds)
              |> Option.map(~f=List.unzip)
            | _ => None
            },
        es,
      );

    let data_opt = OptUtil.sequence(data);
    switch (data_opt) {
    | Some(data) =>
      let (headers, rows) = List.unzip(data);
      switch (headers) {
      | [] => None
      | [h, ..._]
          when
            List.for_all(
              ~f=List.equal(Option.equal(LabelName.equal), h),
              headers,
            ) =>
        Some((h, rows))
      | _ => None
      };
    | None => None
    };
  | _ => None
  };
