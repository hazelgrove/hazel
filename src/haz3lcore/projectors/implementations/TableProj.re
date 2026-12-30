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

/* Map a cell expression to the splice hosting it in the projector's
 * syntax, if any. [splices] are this projector's own splice children;
 * checking membership guards against stale elaborated forms and
 * against splices belonging to a projector nested inside a cell. From
 * #2415. */
let cell_splice_id = (splices, e: Exp.t): option(Id.t) =>
  Option.filter(first_splice_id(e), ~f=id => Id.Map.mem(splices, id));

let table =
    (
      info,
      ~parent as _: external_action => Ui_effect.t(unit),
      (headers, rows): (list(LabeledTuple.label), list(list(Exp.t))),
      ~view_seg: (Sort.t, Segment.t) => Node.t,
      ~splice_view: View.splice_view,
      ~splices: list(Base.splice),
    ) => {
  let splices = Segment.index_splices(splices);
  let numeric = numeric_columns(rows);
  let splice_cell = (e: Exp.t) =>
    cell_splice_id(splices, e)
    |> Option.map(~f=id =>
         Node.div(
           ~attrs=[Attr.classes(["cell-splice"])],
           [splice_view(id)],
         )
       );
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
    ~rows=
      List.map(
        ~f=row_cells(~numeric, info.utility, view_seg, ~splice_cell),
        rows,
      ),
  );
};

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = unit;

  let init = (any: Any.t, seg: Base.segment) =>
    switch (table_of(any)) {
    | None => None
    | Some(_) =>
      /* Editable cells: wrap each cell value of the (raw) selected
       * syntax in a splice. Splices are transparent to statics, so
       * headers can still be inferred from the elaborated form. If the
       * syntax isn't literally a list of tuples, keep it unchanged and
       * render read-only as before. */
      let override =
        splice_table_cells(seg) |> Option.map(~f=seg => Syntax(seg));
      Some(((), override));
    };

  let focusable =
    Focusable.{
      pointer: None,
      keyboard: None,
    };
  let elaborate_syntax = true;
  /* The size of one cell, on the character grid: a splice cell is as big
   * as its sub-editor's content, with room for the sub-editor's margin;
   * another as its abbreviated value. Shared by [placeholder] and
   * [splice_rows], so the space left and the splices' rows agree. */
  let cell_size =
      (splices, splice_size: View.splice_size, e: Exp.t): Util.Size.t =>
    switch (cell_splice_id(splices, e)) {
    | Some(id) =>
      let size = splice_size(id);
      {
        width: size.width + 2,
        height: max(1, size.height),
      };
    | None => {
        width:
          snd(Abbreviate.abbreviate_exp(~available=max_column_length, e)),
        height: 1,
      }
    };
  let row_heights_of = (sizes: list(list(Util.Size.t))): list(int) =>
    List.map(sizes, ~f=row =>
      List.fold(row, ~init=1, ~f=(h, s: Util.Size.t) => max(h, s.height))
    );
  /* Beyond this row count the table switches to scrolled mode with
   * sticky headers — see proj-table.css's `:has(tbody tr:nth-child(10))`
   * selector. Must stay in sync with that threshold. */
  let scroll_threshold_rows = 10;
  /* The rows the block leaves for the data rows: one-line rows scroll past
   * the threshold, as the style sheet does; content of many lines in a
   * splice makes the table taller. */
  let block_height = (row_heights: list(int)): int => {
    let total_rows = List.sum((module Int), row_heights, ~f=Fn.id);
    let num_rows = List.length(row_heights);
    total_rows == num_rows
      ? min(num_rows, scroll_threshold_rows) : total_rows;
  };
  /* Has no context menu items for its splices yet. */
  let context_actions = (_, _, ~splice as _) => [];
  let placeholder = (_, info, splice_size: View.splice_size) =>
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
      /* Per-column padding, in characters: proj-table.css pads a heading and a
       * cell by 1.6ch on each side, and draws both in a font a little smaller
       * than the editor's. */
      let per_column_padding_chars = 3;
      let splices =
        Segment.direct_splices(info.syntax) |> Segment.index_splices;
      let sizes =
        List.map(rows, ~f=List.map(~f=cell_size(splices, splice_size)));

      /* The browser makes each column as wide as its widest cell, which may
       * be in a different row for each. */
      let content_chars =
        List.fold(
          sizes,
          ~init=List.map(~f=heading_width(info.utility), header),
          ~f=(widths, row) =>
          List.mapi(widths, ~f=(i, width) =>
            switch (List.nth(row, i)) {
            | Some(size: Util.Size.t) => max(width, size.width)
            | None => width
            }
          )
        )
        |> List.sum((module Int), ~f=Fn.id);

      let num_cols = List.length(header);
      ProjectorCore.Shape.{
        vertical: Block(block_height(row_heights_of(sizes))),
        horizontal:
          outer_padding_chars
          + content_chars
          + num_cols
          * per_column_padding_chars,
      };
    };
  /* The row of each cell splice in the block: one for the header, and
   * the heights of the data rows above it. The block leaves out the
   * header (see placeholder), so the last row's lands one past the block,
   * as the drawn table is one header taller than its block. Scrolled, a
   * cell's row depends on the scroll, so rows are kept in the block as a
   * best guess. */
  let splice_rows = (_, info, splice_size: View.splice_size) =>
    switch (get(info)) {
    | None => Id.Map.empty
    | Some((_, rows)) =>
      let splices =
        Segment.direct_splices(info.syntax) |> Segment.index_splices;
      let sizes =
        List.map(rows, ~f=List.map(~f=cell_size(splices, splice_size)));
      let heights = row_heights_of(sizes);
      let block = block_height(heights);
      let scrolled = block < List.sum((module Int), heights, ~f=Fn.id);
      let clamp = offset =>
        scrolled ? min(offset, max(0, block - 1)) : offset;
      let (_, map) =
        List.fold2_exn(
          rows,
          heights,
          ~init=(1, Id.Map.empty),
          ~f=((offset, map), row, height) => {
            let row_offset = clamp(offset);
            let map =
              List.fold(row, ~init=map, ~f=(map, e: Exp.t) =>
                switch (cell_splice_id(splices, e)) {
                | Some(id) => Id.Map.set(map, ~key=id, ~data=row_offset)
                | None => map
                }
              );
            (offset + height, map);
          },
        );
      map;
    };
  let update = (model, _, _) => model;
  let error = (_, info) =>
    switch (get(info)) {
    | Some(_) => None
    | None => Some(ProjectorBase.{ message: error_message })
    };

  let view =
      (
        { info, parent, view_seg, splice_view, splices, _ }:
          View.args(model, action),
      )
      : View.t =>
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
          [table(info, ~view_seg, ~splice_view, ~splices, ~parent, data)],
        ),
      )
    };
};
