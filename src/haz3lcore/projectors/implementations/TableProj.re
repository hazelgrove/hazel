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
 * against splices belonging to a projector nested inside a cell. */
let cell_splice_id = (splices: list(Base.splice), e: Exp.t): option(Id.t) =>
  switch (first_splice_id(e)) {
  | Some(id)
      when List.exists(splices, ~f=(s: Base.splice) => Id.equal(s.id, id)) =>
    Some(id)
  | _ => None
  };

/* An editable column header: commits a whole-table label rename on
 * change (Enter/blur). Rewriting happens by label string, so it is
 * immune to elaboration reordering the columns. Invalid names make
 * rename_label decline and the rename is dropped. */
let header_input =
    (info: info, ~parent: external_action => Ui_effect.t(unit), h: string)
    : Node.t =>
  Node.input(
    ~attrs=[
      Attr.classes(["column-label", "column-label-input"]),
      Attr.value(h),
      /* Keys typed here belong to the input, not the editor. */
      Attr.on_keydown(_ => Effect.Stop_propagation),
      Attr.on_keyup(_ => Effect.Stop_propagation),
      Attr.on_pointerdown(_ => Effect.Stop_propagation),
      Attr.on_change((evt, new_label) =>
        if (String.equal(new_label, h)) {
          Effect.Ignore;
        } else {
          switch (rename_label(info.syntax, ~from=h, ~to_=new_label)) {
          | Some(seg) => parent(SetSyntax(seg))
          | None =>
            /* Declined rename: put the current name back in the DOM —
             * the vdom's value can't reset it (its diff key, [h], is
             * unchanged). */
            Js_of_ocaml.(
              {
                Js.Opt.iter(evt##.target, target =>
                  Js.Opt.iter(
                    Dom_html.CoerceTo.input(Js.Unsafe.coerce(target)), input =>
                    input##.value := Js.string(h)
                  )
                );
                Effect.Ignore;
              }
            )
          };
        }
      ),
    ],
    (),
  );

let table =
    (
      info,
      ~parent: external_action => Ui_effect.t(unit),
      (headers, rows): (list(LabeledTuple.label), list(list(Exp.t))),
      ~view_seg: (Sort.t, Segment.t) => Node.t,
      ~splice_view: View.splice_view,
      ~splices: list(Base.splice),
    ) => {
  let splice_cell = (e: Exp.t) =>
    cell_splice_id(splices, e)
    |> Option.map(~f=id =>
         Node.div(
           ~attrs=[Attr.classes(["cell-splice"])],
           [splice_view(id)],
         )
       );
  let renameable = renameable_labels(info.syntax);
  /* Renameable columns get an input; the rest get a span. Both carry
     `.column-label`, the class the stylesheet hangs header typography
     off -- a bare <th> inherits whatever colour is going, which in dark
     was the muted code colour, 22 points of lightness off the header's
     own fill. header_input applies the class itself (plus
     `.column-label-input`), so only the static side adds it here. */
  let header_cell = (h: string): Node.t =>
    List.mem(renameable, h, ~equal=String.equal)
      ? Node.th([header_input(info, ~parent, h)])
      : Node.th([
          Node.span(
            ~attrs=[Attr.classes(["column-label"])],
            [Node.text(h)],
          ),
        ]);
  table_view(
    ~header_cells=List.map(~f=header_cell, headers),
    ~rows=List.map(~f=row_cells(info.utility, view_seg, ~splice_cell), rows),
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
  let dynamics = false;
  let elaborate_syntax = true;
  /* Intrinsic size of one cell, in character-grid units: splice cells
   * size around their sub-editor content, other cells around their
   * abbreviated value text. Shared by [placeholder] and [splice_rows]
   * so reserved space and reported splice positions agree. */
  let cell_size = (splices, splice_size: View.splice_size, e: Exp.t): Point.t =>
    switch (cell_splice_id(splices, e)) {
    | Some(id) =>
      let size = splice_size(id);
      Point.{
        row: max(1, size.row + 1),
        /* Room for the sub-editor's horizontal cell margin. */
        col: size.col + 2,
      };
    | None =>
      Point.{
        row: 1,
        col:
          Abbreviate.abbreviate_exp(~available=max_column_length, e) |> snd,
      }
    };
  let row_heights_of = (sizes: list(list(Point.t))): list(int) =>
    List.map(sizes, ~f=row =>
      row |> List.map(~f=(p: Point.t) => p.row) |> List.fold(~init=1, ~f=max)
    );
  /* Beyond this row count the table switches to scrolled mode with
   * sticky headers — see proj-table.css's `:has(tbody tr:nth-child(10))`
   * selector. Must stay in sync with that threshold. */
  let scroll_threshold_rows = 10;
  /* Vertical space the block reserves for the data rows: single-line
   * rows scroll past the threshold (matching the CSS); multi-line
   * splice content just makes the table taller. */
  let block_height = (row_heights: list(int)): int => {
    let total_rows = List.sum((module Int), row_heights, ~f=Fn.id);
    let num_rows = List.length(row_heights);
    total_rows == num_rows
      ? min(num_rows, scroll_threshold_rows) : total_rows;
  };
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
      /* Approximate per-column cell padding, in characters. */
      let per_column_padding_chars = 2;
      let splices = Segment.direct_splices(info.syntax);
      let sizes =
        List.map(rows, ~f=List.map(~f=cell_size(splices, splice_size)));

      let header_row_chars =
        List.sum((module Int), header, ~f=Unicode.Width.columns_of_string);
      let widest_row_chars =
        sizes
        |> List.map(~f=row =>
             List.sum((module Int), row, ~f=(p: Point.t) => p.col)
           )
        |> List.fold_left(~f=max, ~init=0, _);
      let content_chars = max(header_row_chars, widest_row_chars);

      let row_heights = row_heights_of(sizes);
      let num_cols = List.length(header);
      ProjectorCore.Shape.{
        vertical: Block(block_height(row_heights)),
        horizontal:
          outer_padding_chars
          + content_chars
          + num_cols
          * per_column_padding_chars,
      };
    };
  /* Row offset of each cell splice within the block: one row for the
   * header, plus the cumulative height of the data rows above it. The
   * header is not counted in the block's height (see placeholder), so
   * the last row's offset lands one row past the block — matching the
   * rendered table, which is one header taller than its block. In
   * scrolled mode a cell's on-screen position depends on the scroll
   * state, so offsets are clamped to the block as a best effort. */
  let splice_rows = (_, info, splice_size: View.splice_size) =>
    switch (get(info)) {
    | None => Id.Map.empty
    | Some((_header, rows)) =>
      let splices = Segment.direct_splices(info.syntax);
      let sizes =
        List.map(rows, ~f=List.map(~f=cell_size(splices, splice_size)));
      let heights = row_heights_of(sizes);
      let scrolled =
        block_height(heights) < List.sum((module Int), heights, ~f=Fn.id);
      let clamp = offset =>
        scrolled ? min(offset, max(0, block_height(heights) - 1)) : offset;
      let (_, map) =
        List.fold2_exn(
          rows,
          heights,
          ~init=(1, Id.Map.empty),
          ~f=((offset, map), row, height) => {
            let map =
              List.fold(row, ~init=map, ~f=(map, e: Exp.t) =>
                switch (cell_splice_id(splices, e)) {
                | Some(id) => Id.Map.set(map, ~key=id, ~data=clamp(offset))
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

  /* A fresh column label colliding with neither the syntactic labels
   * nor the (possibly type-derived) rendered headers. */
  let fresh_column_label = (info: info): string => {
    let taken =
      List.filter_map(~f=Fn.id, TableCore.row_labels(info.syntax, 0))
      @ (
        switch (get(info)) {
        | Some((headers, _)) => headers
        | None => []
        }
      );
    let rec go = n => {
      let candidate = "col" ++ string_of_int(n);
      List.mem(taken, candidate, ~equal=String.equal)
        ? go(n + 1) : candidate;
    };
    go(1);
  };

  /* Row/column operations offered in the context menu inside a cell
   * splice. Each precomputes the resulting syntax; operations that
   * don't apply (single row/column, unexpected shape) are omitted. */
  let context_actions = ((), info: info, ~splice: Id.t) =>
    switch (TableCore.find_cell(info.syntax, splice)) {
    | None => []
    | Some({ row, col, n_rows, n_cols }) =>
      let mk = (label, result: option(Base.segment)) =>
        switch (result) {
        | Some(seg) => [
            ProjectorBase.{
              label,
              action: SetSyntax(seg),
            },
          ]
        | None => []
        };
      /* New columns are labeled only when the clicked row's cells are:
       * auto-labeled tables get their headers from the type, and a
       * mixed labeled/unlabeled row would change the elaborated order. */
      let labeled =
        TableCore.row_labels(info.syntax, row)
        |> List.for_all(~f=Option.is_some);
      let col_label = () => labeled ? Some(fresh_column_label(info)) : None;
      let syntax = info.syntax;
      mk(
        "Insert row above",
        TableCore.insert_row(syntax, ~at=row, ~template=row),
      )
      @ mk(
          "Insert row below",
          TableCore.insert_row(syntax, ~at=row + 1, ~template=row),
        )
      @ (
        n_rows > 1
          ? mk("Delete row", TableCore.remove_row(syntax, ~at=row)) : []
      )
      @ mk(
          "Insert column left",
          TableCore.insert_col(syntax, ~at=col, ~label=col_label()),
        )
      @ mk(
          "Insert column right",
          TableCore.insert_col(syntax, ~at=col + 1, ~label=col_label()),
        )
      @ (
        n_cols > 1
          ? mk("Delete column", TableCore.remove_col(syntax, ~at=col)) : []
      );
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
