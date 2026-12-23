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

/* A column is numeric when every cell is a number literal (possibly negated). Renderers
 * tag such columns (header included) with `numeric` so the stylesheet can
 * right-align them and their digits line up. */
let rec is_number = (e: Exp.t): bool =>
  switch (e.term) {
  | Atom(a) =>
    switch (Atom.cls_of_t(a)) {
    | Int
    | SInt
    | Nat
    | Float => true
    | Bool
    | String => false
    }
  /* `-5` parses as a negation applied to the literal 5 */
  | UnOp(op, arg) =>
    switch (op) {
    | Int(Minus)
    | SInt(Minus)
    | Nat(Minus)
    | Float(Minus) => is_number(arg)
    | Bool(Not) => false
    }
  /* Every literal is an Atom and every prefix operator a UnOp, both listed
     in full above, so no other form, now or later, is a number literal */
  | _ => false
  };

let numeric_columns = (rows: list(list(Exp.t))): list(bool) =>
  switch (rows) {
  | [] => []
  | [first, ..._] =>
    List.mapi(
      ~f=
        (i, _) =>
          List.for_all(
            ~f=
              row =>
                switch (List.nth(row, i)) {
                | Some(e) => is_number(e)
                | None => false
                },
            rows,
          ),
      first,
    )
  };

let numeric_attrs = (numeric: list(bool), i: int): list(Attr.t) =>
  switch (List.nth(numeric, i)) {
  | Some(true) => [Attr.classes(["numeric"])]
  | Some(false)
  | None => []
  };

/* --- Table Assembly --- */

let row_cells =
    (~numeric: list(bool)=[], utility: utility, view_seg, row: list(Exp.t))
    : list(Node.t) =>
  List.mapi(
    ~f=
      (i, e) =>
        Node.td(
          ~attrs=numeric_attrs(numeric, i),
          [value_view(utility, view_seg, e)],
        ),
    row,
  );

let table_view =
    (~header_cells: list(Node.t), ~rows: list(list(Node.t))): Node.t =>
  Node.table(
    ~attrs=[Attr.classes(["table"])],
    [
      Node.thead([Node.tr(header_cells)]),
      Node.tbody(List.map(~f=r => Node.tr(r), rows)),
    ],
  );

/* The width of each column's cells, in characters. Printing every cell to
 * measure it would cost as much as drawing them all, so only those are that may
 * be wider than the ones before them, going by what the abbreviation says of
 * its length. That leaves out the parentheses that a tuple is printed in, and
 * is too low for what isn't data (`<function>`): hence the first is printed. */
let column_widths = (utility: utility, rows: list(list(Exp.t))): list(int) => {
  let printed = abbreviated =>
    snd(ProbeUtil.seg_of_exp(utility, abbreviated));
  let tuples = (e: Exp.t): int => {
    let count = ref(0);
    ignore(
      Exp.map_term(
        ~f_exp=
          (continue, e) => {
            switch (e.term) {
            | Tuple(_) => incr(count)
            | _ => ()
            };
            continue(e);
          },
        e,
      ),
    );
    count^;
  };
  let widest = (width: int, e: Exp.t): int => {
    let (abbreviated, length) = ProbeUtil.abbreviate(max_column_length, e);
    if (width == 0 || length + 2 * tuples(abbreviated) > width) {
      max(width, printed(abbreviated));
    } else {
      width;
    };
  };
  switch (rows) {
  | [] => []
  | [first, ..._] =>
    List.fold(
      rows,
      ~init=List.map(~f=_ => 0, first),
      ~f=List.map2_exn(~f=widest),
    )
  };
};

/* The rows above and below those drawn are one row each, as tall as they are
 * together, and the one above holds each column open. Drawing from an even
 * row to an even row keeps the stripes. */
let table_window =
    (
      ~drawn: DrawerWindow.range,
      ~widths: list(int),
      ~header_cells: list(Node.t),
      ~row: list(Exp.t) => list(Node.t),
      rows: list(list(Exp.t)),
    )
    : Node.t => {
  let total = List.length(rows);
  /* Of a table that ends above what shows, the last rows: the styles know the
   * table's end by them. */
  let first = min(drawn.first, max(0, total - 1)) / 2 * 2;
  let past = {
    let past = max(first, min(drawn.past, total));
    min(past + past mod 2, total);
  };
  let undrawn = (n: int, cells: list(Node.t)): Node.t =>
    Node.tr(
      ~attrs=[
        Attr.classes(["undrawn-rows"]),
        Attr.create("style", Printf.sprintf("--undrawn-rows: %d", n)),
      ],
      cells,
    );
  /* As a cell (value_view), but with room in place of code */
  let hold_open = (width: int): Node.t =>
    Node.td([
      Node.div(
        ~attrs=[Attr.classes(["value"])],
        [
          Node.div(
            ~attrs=[
              Attr.classes(["code"]),
              Attr.create("style", Printf.sprintf("width: %dch", width)),
            ],
            [],
          ),
        ],
      ),
    ]);
  Node.table(
    ~attrs=[Attr.classes(["table"])],
    [
      Node.thead([Node.tr(header_cells)]),
      Node.tbody([undrawn(first, List.map(~f=hold_open, widths))]),
      Node.tbody(
        List.map(
          ~f=r => Node.tr(row(r)),
          List.sub(rows, ~pos=first, ~len=past - first),
        )
        @ (past < total ? [undrawn(total - past, [])] : []),
      ),
    ],
  );
};

/* --- Table Parsing --- */

type table_data = (list(option(string)), list(list(Exp.t)));

let rec extract_entry = (e: Exp.t): option((option(string), Exp.t)) =>
  switch (e.term) {
  | Parens(inner) => extract_entry(inner)
  | TupLabel({ term: Label(l), _ }, v) => Some((Some(l), v))
  | TupLabel({ term: EmptyHole, _ }, v) => Some((None, v))
  | _ => None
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

    let data_opt = Option.all(data);
    switch (data_opt) {
    | Some(data) =>
      let (headers, rows) = List.unzip(data);
      switch (headers) {
      | [] => None
      | [h, ..._]
          when
            List.for_all(
              ~f=List.equal(Option.equal(String.equal), h),
              headers,
            ) =>
        Some((h, rows))
      | _ => None
      };
    | None => None
    };
  | _ => None
  };
