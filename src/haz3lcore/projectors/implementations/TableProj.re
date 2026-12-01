open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;
open TableCore;

let error_message = "Elaborated syntax is not a table: list of labeled tuples with consistent labels.";

/* The table's labels, when every column has one */
let labeled = ((headers, rows)) =>
  OptUtil.traverse(Fn.id, headers) |> Option.map(~f=hs => (hs, rows));

/* A table's cells, printed, with their widths */
type cells = list(list((Segment.t, int)));

/* The table is drawn from the internal term at it: the elaborated one in an
   editor of written code, the evaluated one in a result. Without either, as
   when statics is off, it is drawn from what is written. */
let get = (info: info): option((list(LabeledTuple.label), cells)) => {
  let internal =
    switch (info.elaborated, info.term_info) {
    | (Some(elab_exp), _) => Some(elab_exp)
    | (None, Some(Internal({term: Exp(d), _}))) => Some(d)
    | (None, Some(Internal({term: Pat(_), _}) | Written(_)) | None) => None
    };
  switch (internal, info.utility.seg_to_term(info.syntax)) {
  | (Some(exp), _) =>
    Option.bind(parse_table(exp), ~f=labeled)
    |> Option.map(~f=((headers, rows)) =>
         (
           headers,
           List.map(
             rows,
             ~f=
               List.map(
                 ~f=
                   ProbeUtil.abbreviated_seg_of(
                     info.utility,
                     max_column_length,
                   ),
               ),
           ),
         )
       )
  | (None, Some(Exp(exp))) =>
    let printed = e => {
      let seg = info.utility.written_to_seg(~inline=true, Exp(e));
      (seg, ProbeUtil.len_seg(info.utility, seg));
    };
    Option.bind(Written.parse_table(exp), ~f=labeled)
    |> Option.map(~f=((headers, rows)) =>
         (headers, List.map(rows, ~f=List.map(~f=printed)))
       );
  | (None, Some(_) | None) => None
  };
};

let table =
    (
      ~parent as _: external_action => Ui_effect.t(unit),
      (headers, rows): (list(LabeledTuple.label), cells),
      ~view_seg: (Sort.t, Segment.t) => Node.t,
    ) =>
  table_view(
    /* Same shape as TableRenderer's headers, `.column-label` included: the
       stylesheet hangs header typography off that class, so a bare <th> gets
       whatever color it happens to inherit -- which in dark was the muted
       code color, 22 points of lightness off the header's own fill. */
    ~header_cells=
      List.map(
        ~f=
          h =>
            Node.th([
              Node.span(
                ~attrs=[Attr.classes(["column-label"])],
                [Node.text(LabelName.to_string(h))],
              ),
            ]),
        headers,
      ),
    ~rows=
      List.map(rows, ~f=row =>
        printed_row_cells(view_seg, List.map(~f=fst, row))
      ),
  );

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model = unit;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action = unit;

  let init = (any: SyntaxTerm.any) =>
    switch (any) {
    | Exp(exp) =>
      Option.bind(Written.parse_table(exp), ~f=labeled)
      |> Option.map(~f=_ => ())
    | _ => None
    };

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
      /* Approximate per-column cell padding, in characters. */
      let per_column_padding_chars = 2;
      /* Beyond this row count the table switches to scrolled mode with
       * sticky headers — see proj-table.css's `:has(tbody tr:nth-child(10))`
       * selector. Must stay in sync with that threshold. */
      let scroll_threshold_rows = 10;

      let header_row_chars =
        header
        |> List.map(~f=h =>
             Unicode.Width.columns_of_string(LabelName.to_string(h))
           )
        |> List.fold_left(~f=(+), ~init=0);
      let widest_row_chars =
        rows
        |> List.map(~f=row =>
             row |> List.map(~f=snd) |> List.fold_left(~f=(+), ~init=0, _)
           )
        |> List.fold_left(~f=max, ~init=0, _);
      let content_chars = max(header_row_chars, widest_row_chars);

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
    | None => Some(ProjectorBase.{message: error_message})
    };

  let view = ({info, parent, view_seg, _}: View.args(model, action)): View.t =>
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
          [table(~view_seg, ~parent, data)],
        ),
      )
    };
};
