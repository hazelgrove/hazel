open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;
open TableCore;

let error_message = "Elaborated syntax is not a table: list of labeled tuples with consistent labels.";

let table_of =
    (any: Any.t): option((list(LabeledTuple.label), list(list(Exp.t)))) =>
  switch (any) {
  | Exp(exp) =>
    parse_table(exp)
    |> Option.bind(_, ~f=((headers, rows)) =>
         OptUtil.traverse(Fn.id, headers) |> Option.map(~f=hs => (hs, rows))
       )
  | _ => None
  };

type display =
  | Ready((list(LabeledTuple.label), list(list(Exp.t))))
  | Written({error: bool});

/* Written headers can be drawn immediately. A missing header may still
   come from the surrounding type, so wait before reporting an error. */
let get = (info: info) => {
  let rows =
    switch (info.elaborated) {
    | Current(_, Some(exp)) => table_of(Exp(exp))
    | Current(_, None)
    | NotAsked
    | Pending(_) =>
      Option.bind(info.utility.seg_to_term(info.syntax), ~f=table_of)
    };
  switch (rows, info.elaborated) {
  | (Some(data), _) => Ready(data)
  | (None, Pending(_)) => Written({ error: false })
  | (None, _) => Written({ error: true })
  };
};

let table =
    (
      info,
      ~parent as _: external_action => Ui_effect.t(unit),
      (headers, rows): (list(LabeledTuple.label), list(list(Exp.t))),
      ~view_seg: (Sort.t, Segment.t) => Node.t,
    ) => {
  let numeric = numeric_columns(rows);
  table_view(
    ~header_cells=
      List.mapi(
        ~f=
          (i, h) =>
            Node.th(
              ~attrs=numeric_attrs(numeric, i),
              [heading_view(info.utility, view_seg, h)],
            ),
        headers,
      ),
    ~rows=List.map(~f=row_cells(~numeric, info.utility, view_seg), rows),
  );
};

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = unit;

  let init = (any: Any.t) => Option.map(table_of(any), ~f=ignore);

  let focusable =
    Focusable.{
      pointer: None,
      keyboard: None,
    };
  let elaborate_syntax = true;
  let placeholder = (_, info) =>
    switch (get(info)) {
    | Written({ error }) =>
      let s = info.utility.seg_to_string(info.syntax);
      let lines = String.split(s, ~on='\n');
      let n_lines = List.length(lines);
      let max_width = Unicode.Width.max_columns(lines);
      /* Block counts extra lines. Only a checked error needs a banner. */
      ProjectorCore.Shape.{
        vertical: Block(error ? n_lines : n_lines - 1),
        horizontal:
          error
            ? max(max_width, Unicode.Width.columns_of_string(error_message))
            : max_width,
      };
    | Ready((header, rows)) =>
      /* Outer space reserved for the table frame itself (border + the
       * .table-inner wrapper's 5px horizontal padding, approximated). */
      let outer_padding_chars = 4;
      /* Per-column padding, in characters: proj-table.css pads a heading and a
       * cell by 1.6ch on each side, and draws both in a font a little smaller
       * than the editor's. */
      let per_column_padding_chars = 3;
      /* Beyond this row count the table switches to scrolled mode with
       * sticky headers — see proj-table.css's `:has(tbody tr:nth-child(10))`
       * selector. Must stay in sync with that threshold. */
      let scroll_threshold_rows = 10;

      /* The browser makes each column as wide as its widest cell, which may
       * be in a different row for each. */
      let content_chars =
        List.map2_exn(
          List.map(~f=heading_width(info.utility), header),
          column_widths(info.utility, rows),
          ~f=max,
        )
        |> List.sum((module Int), ~f=Fn.id);

      let num_rows = List.length(rows);
      let num_cols = List.length(header);
      ProjectorCore.Shape.{
        vertical: Block(min(num_rows, scroll_threshold_rows)),
        horizontal:
          outer_padding_chars
          + content_chars
          + num_cols
          * per_column_padding_chars,
      };
    };
  let update = (model, _, _) => model;
  let error = (_, info) =>
    switch (get(info)) {
    | Ready(_)
    | Written({ error: false }) => None
    | Written({ error: true }) =>
      Some(ProjectorBase.{ message: error_message })
    };

  let view =
      ({ info, parent, view_seg, _ }: View.args(model, action)): View.t =>
    switch (get(info)) {
    | Written({ error }) =>
      let seg = Segment.unparenthesize(info.syntax);
      let sort = Segment.sort_of(Segment.skel(seg), seg);
      let syntax = view_seg(sort, seg);
      if (error) {
        let banner =
          Node.div(
            ~attrs=[Attr.classes(["table-error-banner"])],
            [Node.text(error_message)],
          );
        View.mk(
          ~error=true,
          Node.div(
            ~attrs=[Attr.classes(["table-inner"])],
            [banner, syntax],
          ),
        );
      } else {
        View.mk(syntax);
      };
    | Ready(data) =>
      View.mk(
        Node.div(
          ~attrs=[Attr.classes(["table-inner"])],
          [table(info, ~view_seg, ~parent, data)],
        ),
      )
    };
};
