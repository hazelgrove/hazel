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
