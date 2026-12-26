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

/* --- Heading Rendering --- */

/* A heading is its label as code writes it, printed and drawn as a label in
 * the editor is: the style sheets for code give it its font and color, and a
 * name that needs backticks has them. */
let heading_seg = (utility: utility, name: LabeledTuple.label): Segment.t =>
  utility.label_to_seg(~inline=true, Label.temp(Label(name)));

/* In code columns */
let heading_width = (utility: utility, name: LabeledTuple.label): int =>
  heading_seg(utility, name)
  |> utility.seg_to_string
  |> Unicode.Width.columns_of_string;

let heading_view =
    (utility: utility, view_seg, name: LabeledTuple.label): Node.t =>
  Node.span(
    ~attrs=[Attr.classes(["column-label"])],
    [view_seg(Sort.Label, heading_seg(utility, name))],
  );

/* A column is numeric when every cell is printed as a number: a literal,
 * possibly negated, whatever value_view leaves out around it. Renderers
 * tag such columns (header included) with `numeric` so the stylesheet can
 * right-align them and their digits line up. */
let rec is_number = (e: Exp.t): bool =>
  switch (Exp.strip_wrappers(e).term) {
  | Asc(e, _) => is_number(e)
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
  /* Beside those, every literal is an Atom and every prefix operator a UnOp, both listed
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

/* What a printed value has beyond the length its abbreviation counted: the
 * parentheses around a tuple. None if that length says nothing of it, as what
 * stands for a value that can't be shown (`<function>`) isn't counted. */
let rec uncounted = (abbreviated: Exp.t): option(int) => {
  let all = (es: list(Exp.t)): option(int) =>
    List.fold(es, ~init=Some(0), ~f=(sum, e) =>
      Option.map2(sum, uncounted(e), ~f=(+))
    );
  switch (abbreviated.term) {
  | Atom(_)
  | LabelLit(_) => Some(0)
  | Var(s) when String.is_prefix(s, ~prefix=Abbreviate.flat_ellipses) =>
    Some(0)
  | Parens(e) => uncounted(e)
  | ListLit((es, _)) => all(es)
  | Tuple(es) =>
    Option.map(all(List.map(es, ~f=TupleEntry.value)), ~f=(+)(2))
  | _ => None
  };
};

/* Printing every cell to measure it would cost as much as drawing them all, so
 * only those are that may be wider than the ones before them. */
let column_widths = (utility: utility, rows: list(list(Exp.t))): list(int) => {
  let widest = (width: int, e: Exp.t): int => {
    let (abbreviated, counted) =
      ProbeUtil.abbreviate(utility, max_column_length, e);
    switch (uncounted(abbreviated)) {
    | Some(more) when counted + more <= width => width
    | Some(_)
    | None => max(width, snd(ProbeUtil.seg_of_exp(utility, abbreviated)))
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

let table_preview =
    (
      ~max_rows: int,
      ~widths: list(int),
      ~header_cells: list(Node.t),
      ~row: list(Exp.t) => list(Node.t),
      rows: list(list(Exp.t)),
    )
    : Node.t => {
  /* Besides the header and the line that says what is left out */
  let (shown, left_out) = List.split_n(rows, max(0, max_rows - 2));
  let left_out = List.length(left_out);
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
      Node.tbody(List.map(~f=r => Node.tr(row(r)), shown)),
      Node.create(
        "tfoot",
        [
          Node.tr(List.map(~f=hold_open, widths)),
          Node.tr(
            ~attrs=[Attr.classes(["rows-left-out"])],
            [
              Node.td(
                ~attrs=[Attr.colspan(List.length(header_cells))],
                [
                  Node.text(
                    Printf.sprintf(
                      "+%d %s",
                      left_out,
                      left_out == 1 ? "row" : "rows",
                    ),
                  ),
                ],
              ),
            ],
          ),
        ],
      ),
    ],
  );
};

/* --- Table Parsing --- */

type table_data = (list(option(string)), list(list(Exp.t)));

let extract_entry =
    (entry: TupleEntry.t(Exp.t)): option((option(string), Exp.t)) =>
  switch (entry) {
  | Labeled(_, { term: Label(l), _ }, v) => Some((Some(l), v))
  | Labeled(_, { term: EmptyHole, _ }, v) => Some((None, v))
  | Labeled(_, { term: Invalid(_) | MultiHole(_) | ExplicitNonlabel, _ }, _)
  | Unlabeled(_) => None
  };

/* Close any open signatures inside a row before running Ascriptions, which
 * reads closed signatures only. */
let close_open_sigs = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_typ=
      (continue, ty) =>
        Typ.has_open_sig(ty) ? TypeDecl.close(Ctx.empty, ty) : continue(ty),
    e,
  );

/* Peel Parens and push outer Asc wrappers into the tuple so labeled
 * entries surface in their normal shape. Revisit if elaboration changes
 * how it adds ascriptions to list rows. The rows are as written, and evaluation
 * reads closed signatures only. */
let normalize_row = (e: Exp.t): Exp.t => {
  let rec go = (~closed, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Parens(inner) => go(~closed, inner)
    | Asc(_, _) =>
      let e = closed ? e : close_open_sigs(e);
      let stepped = Ascriptions.transition_multiple(e);
      phys_equal(stepped, e) ? e : go(~closed=true, stepped);
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Projector(_)
    | Splice(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => e
    };
  go(~closed=false, e);
};

let parse_table = (exp: Exp.t): option(table_data) =>
  switch (exp.term) {
  | ListLit((es, _)) =>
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
