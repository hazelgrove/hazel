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

/* Table cells: [splice_cell] may claim a cell (e.g. rendering an
 * editable sub-editor for its splice); unclaimed cells render as
 * read-only abbreviated values. */
let row_cells =
    (
      ~numeric: list(bool)=[],
      utility: utility,
      view_seg,
      ~splice_cell: Exp.t => option(Node.t)=_ => None,
      row: list(Exp.t),
    )
    : list(Node.t) =>
  List.mapi(
    ~f=
      (i, e) =>
        Node.td(
          ~attrs=numeric_attrs(numeric, i),
          [
            switch (splice_cell(e)) {
            | Some(cell) => cell
            | None => value_view(utility, view_seg, e)
            },
          ],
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

/* --- Splice Cells ---
 *
 * Piece-level transformation wrapping each cell value of a table
 * literal in a splice, so the table projector can host an editable
 * sub-editor per cell. This works on the raw syntax (rather than
 * going through a term round-trip like VListProj) so the user's
 * formatting and piece ids are preserved exactly, and so it applies
 * even when table shape can only be validated against the elaborated
 * form (auto-labeled tuples). Splices are transparent at
 * term-construction and elaboration time, so headers can still be
 * inferred from the elaborated form and each elaborated cell carries
 * its splice wrapper (and id) along, even when elaboration reorders
 * labeled entries. */

/* Split a segment into (leading secondary, core, trailing secondary). */
let split_outer_secondary =
    (seg: Base.segment): (Base.segment, Base.segment, Base.segment) => {
  let (lead, rest) = Segment.take_while_secondary(seg);
  let (rev_trail, rev_core) = Segment.take_while_secondary(List.rev(rest));
  (lead, List.rev(rev_core), List.rev(rev_trail));
};

/* Split a cell segment at a top-level tuple-label separator
 * (TupleLabeled* infix "="), returning the prefix through the "="
 * tile and the value pieces after it. */
let split_at_label_sep =
    (cell: Base.segment): option((Base.segment, Base.segment)) => {
  let rec go = (prefix, ps: Base.segment) =>
    switch (ps) {
    | [] => None
    | [Base.Tile(t) as eq, ...rest] when Tile.has_label(t, ["="]) =>
      Some((List.rev([eq, ...prefix]), rest))
    | [p, ...rest] => go([p, ...prefix], rest)
    };
  go([], cell);
};

/* Wrap the value part of one cell segment in a splice, leaving any
 * `label =` prefix and surrounding secondary outside the splice.
 * Idempotent: an already-spliced value is left as-is, so re-running
 * on spliced syntax (projector re-init) is a no-op.
 *
 * Splicing inverts printing: a splice is printed in parentheses exactly
 * when Segment.splice_needs_parens holds for its content, so a
 * parenthesized value whose inside needs them is spliced without them
 * (the splice supplies the grouping). Otherwise a cell like `1, 5` would
 * gain a pair of parentheses on every trip through text. From #2415
 * (2415/F17, 2415/F20). */
let wrap_cell_value = (cell: Base.segment): Base.segment => {
  let (label_prefix, value) =
    switch (split_at_label_sep(cell)) {
    | Some((prefix, value)) => (prefix, value)
    | None => ([], cell)
    };
  let (lead, core, trail) = split_outer_secondary(value);
  switch (core) {
  | []
  | [Splice(_)] => cell
  | [p] =>
    /* The inside's outer secondary moves out beside the splice, as in
     * the multi-piece case, so `( 1, 5 )` and `(1, 5)` give the same
     * cell; comments are kept, just outside the cell. */
    let (ilead, inner, itrail) =
      split_outer_secondary(Piece.unparenthesize(p));
    Segment.splice_needs_parens(inner)
      ? label_prefix
        @ lead
        @ ilead
        @ [Piece.mk_splice(inner)]
        @ itrail
        @ trail
      : label_prefix @ lead @ [Piece.mk_splice(core)] @ trail;
  | [_, _, ..._] => label_prefix @ lead @ [Piece.mk_splice(core)] @ trail
  };
};

let map_comma_groups =
    (f: Base.segment => Base.segment, seg: Base.segment): Base.segment =>
  Segment.split_at_commas(seg)
  |> Aba.map_a(f)
  |> Aba.join(Fn.id, p => [p])
  |> List.concat;

/* Wrap each cell value of one row — a parenthesized tuple — in a
 * splice. Returns None if the row isn't syntactically a tuple. */
let wrap_row_cells = (row: Base.segment): option(Base.segment) => {
  let (lead, core, trail) = split_outer_secondary(row);
  switch (core) {
  | [Tile({ children: [tuple_child], _ } as t)]
      when Tile.has_label(t, ["(", ")"]) =>
    let tuple_child = map_comma_groups(wrap_cell_value, tuple_child);
    Some(
      lead
      @ [
        Base.Tile({
          ...t,
          children: [tuple_child],
        }),
      ]
      @ trail,
    );
  | _ => None
  };
};

/* Wrap every cell value of a table literal segment in a splice.
 * Returns None if the syntax isn't a list literal of parenthesized
 * tuples — callers should fall back to a read-only rendering. */
let rec splice_table_cells = (seg: Base.segment): option(Base.segment) => {
  open Util.OptUtil.Syntax;
  let (lead, core, trail) = split_outer_secondary(seg);
  switch (core) {
  | [Tile({ children: [child], _ } as t)]
      when Tile.has_label(t, ["(", ")"]) =>
    let+ child = splice_table_cells(child);
    lead
    @ [
      Base.Tile({
        ...t,
        children: [child],
      }),
    ]
    @ trail;
  | [Tile({ children: [items], _ } as t)]
      when Tile.has_label(t, ["[", "]"]) =>
    let (rows, commas) = Segment.split_at_commas(items);
    /* A row that does not read as cells (unfinished code in one, say) is
       kept exactly as written, unspliced: the other rows keep their cells,
       and the text reads back the same. */
    let rows =
      List.map(rows, ~f=row =>
        Option.value(wrap_row_cells(row), ~default=row)
      );
    let items =
      Aba.mk(rows, commas) |> Aba.join(Fn.id, p => [p]) |> List.concat;
    Some(
      lead
      @ [
        Base.Tile({
          ...t,
          children: [items],
        }),
      ]
      @ trail,
    );
  | _ => None
  };
};

/* The id of the outermost splice term in a cell expression, if any.
 * Elaboration preserves splice wrappers (and their ids), so this maps
 * an elaborated cell back to the splice piece in the projector's
 * syntax even when elaboration reorders or relabels entries. */
let first_splice_id = (e: Exp.t): option(Id.t) => {
  module M = {
    exception Found(Id.t);
  };
  switch (
    Exp.map_term(
      ~f_exp=
        (cont, e) =>
          switch (e.term) {
          | Splice(_) => raise(M.Found(Exp.rep_id(e)))
          | _ => cont(e)
          },
      e,
    )
  ) {
  | exception (M.Found(id)) => Some(id)
  | _ => None
  };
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
