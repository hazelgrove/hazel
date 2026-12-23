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

let get =
    (info: info): option((list(LabeledTuple.label), list(list(Exp.t)))) =>
  switch (info.elaborated) {
  | Some(elab_exp) => table_of(Exp(elab_exp))
  | None => Option.bind(info.syntax |> info.utility.seg_to_term, ~f=table_of)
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
    /* Same shape as TableRenderer's headers, `.column-label` included: the
       stylesheet hangs header typography off that class, so a bare <th> gets
       whatever color it happens to inherit -- which in dark was the muted
       code color, 22 points of lightness off the header's own fill. */
    ~header_cells=
      List.mapi(
        ~f=
          (i, h) =>
            Node.th(
              ~attrs=numeric_attrs(numeric, i),
              [
                Node.span(
                  ~attrs=[Attr.classes(["column-label"])],
                  [Node.text(h)],
                ),
              ],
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
    | None =>
      let s = info.utility.seg_to_string(info.syntax);
      let lines = String.split(s, ~on='\n');
      let n_lines = List.length(lines);
      let max_width = Unicode.Width.max_columns(lines);
      /* +1 vertical line reserved for the inline error banner
       * rendered above the raw syntax in the error view. */
      ProjectorCore.Shape.{
        vertical: Block(n_lines),
        horizontal:
          max(max_width, Unicode.Width.columns_of_string(error_message)),
      };
    | Some((header, rows)) =>
      /* Outer space reserved for the table frame itself (border + the
       * .table-inner wrapper's 5px horizontal padding, approximated). */
      let outer_padding_chars = 4;
      /* Per-column cell padding, in characters: proj-table.css pads a cell by
       * 1.6ch on each side, in a font a little smaller than the code's. */
      let per_column_padding_chars = 3;
      /* Beyond this row count the table switches to scrolled mode with
       * sticky headers — see proj-table.css's `:has(tbody tr:nth-child(10))`
       * selector. Must stay in sync with that threshold. */
      let scroll_threshold_rows = 10;

      /* The browser makes each column as wide as its widest cell, which may
       * be in a different row for each. */
      let content_chars =
        List.fold(
          rows,
          ~init=List.map(~f=Unicode.Width.columns_of_string, header),
          ~f=(widths, row) =>
          List.mapi(widths, ~f=(i, width) =>
            switch (List.nth(row, i)) {
            | Some(e) =>
              max(
                width,
                snd(
                  Abbreviate.abbreviate_exp(~available=max_column_length, e),
                ),
              )
            | None => width
            }
          )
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
    | Some(_) => None
    | None => Some(ProjectorBase.{ message: error_message })
    };

  let view =
      ({ info, parent, view_seg, _ }: View.args(model, action)): View.t =>
    switch (get(info)) {
    | None =>
      let seg = Segment.unparenthesize(info.syntax);
      let sort = Segment.sort_of(Segment.skel(seg), seg);
      let banner =
        Node.div(
          ~attrs=[Attr.classes(["table-error-banner"])],
          [Node.text(error_message)],
        );
      View.mk(
        ~error=true,
        Node.div(
          ~attrs=[Attr.classes(["table-inner"])],
          [banner, view_seg(sort, seg)],
        ),
      );
    | Some(data) =>
      View.mk(
        Node.div(
          ~attrs=[Attr.classes(["table-inner"])],
          [table(info, ~view_seg, ~parent, data)],
        ),
      )
    };
};
