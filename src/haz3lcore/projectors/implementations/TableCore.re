open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* TableCore: Shared table rendering utilities for TableProj and TableRenderer */

/* --- Cell Rendering --- */

let max_column_length = 12;

let cell_view = (view_seg, seg) =>
  Node.div(~attrs=[Attr.classes(["value"])], [view_seg(Sort.Exp, seg)]);

let value_view = (utility: utility, view_seg, exp) => {
  let (seg, _length) =
    ProbeUtil.abbreviated_seg_of(utility, max_column_length, exp);
  cell_view(view_seg, seg);
};

/* --- Table Assembly --- */

let row_cells = (utility: utility, view_seg, row: list(Exp.t)): list(Node.t) =>
  List.map(~f=e => Node.td([value_view(utility, view_seg, e)]), row);

let printed_row_cells = (view_seg, row: list(Segment.t)): list(Node.t) =>
  List.map(~f=seg => Node.td([cell_view(view_seg, seg)]), row);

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

/* A table at a stage: a list of tuples whose entries all have the same
   labels. P peels what can wrap a row. */
module Parse =
       (
         S: Stage.S,
         P: {
           let normalize_row:
             Grammar.Make(S).exp_t(IdTag.tag(S.Tag.w)) =>
             Grammar.Make(S).exp_t(IdTag.tag(S.Tag.w));
         },
       ) => {
  module Tagged = IdTagged.Make(S.Tag);
  type exp = Grammar.Make(S).exp_t(IdTag.tag(S.Tag.w));
  type table_data = (list(option(LabelName.t)), list(list(exp)));

  let extract_entry =
      (entry: Grammar.Make(S).tuple_entry(IdTag.tag(S.Tag.w), exp))
      : option((option(LabelName.t), exp)) =>
    switch (entry) {
    | Labeled(_, {term: Label(l), _}, v) => Some((Some(l), v))
    | Labeled(_, {term: EmptyHole, _}, v) => Some((None, v))
    | Labeled(_, {term: Invalid(_) | MultiHole(_) | ExplicitNonlabel, _}, _)
    | Unlabeled(_) => None
    };

  let parse_table = (exp: exp): option(table_data) =>
    switch (exp.term) {
    | ListLit(es) =>
      let data =
        List.map(
          ~f=
            (e: exp) =>
              switch (P.normalize_row(e).term) {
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
};

/* An elaborated or evaluated table. Peel Parens and push outer Asc wrappers
 * into the tuple so labeled entries surface in their normal shape. Revisit
 * if elaboration changes how it adds ascriptions to list rows. */
include Parse(
          Stage.Internal,
          {
            let rec normalize_row = (e: Exp.t): Exp.t =>
              switch (e.term) {
              | Parens(inner) => normalize_row(inner)
              | Asc(_, _) =>
                let stepped = Ascriptions.transition_multiple(e);
                phys_equal(stepped, e) ? e : normalize_row(stepped);
              | _ => e
              };
          },
        );

/* A written table, whose rows only parentheses wrap */
module Written =
  Parse(
    Stage.Syntax,
    {
      let rec normalize_row = (e: SyntaxTerm.Exp.t): SyntaxTerm.Exp.t =>
        switch (e.term) {
        | Parens(inner) => normalize_row(inner)
        | _ => e
        };
    },
  );
