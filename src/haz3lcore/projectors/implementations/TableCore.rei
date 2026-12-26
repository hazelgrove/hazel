open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* --- Cell Rendering --- */

let max_column_length: int;
let value_view: (utility, (Sort.t, Segment.t) => Node.t, Exp.t) => Node.t;

/* --- Heading Rendering --- */

/* A heading is its label as code writes it, backticks included, drawn as a
   label in the editor is. */
let heading_view:
  (utility, (Sort.t, Segment.t) => Node.t, LabeledTuple.label) => Node.t;
/* Its width, in code columns. */
let heading_width: (utility, LabeledTuple.label) => int;

/* One flag per column: every cell is a number literal. */
let numeric_columns: list(list(Exp.t)) => list(bool);
/* The `numeric` class for column i's header and cells, when it is numeric. */
let numeric_attrs: (list(bool), int) => list(Attr.t);

/* --- Table Assembly --- */

let row_cells:
  (
    ~numeric: list(bool)=?,
    utility,
    (Sort.t, Segment.t) => Node.t,
    ~splice_cell: Exp.t => option(Node.t)=?,
    list(Exp.t)
  ) =>
  list(Node.t);
/* The width of each column's cells, in characters. */
let column_widths: (utility, list(list(Exp.t))) => list(int);
let table_view:
  (~header_cells: list(Node.t), ~rows: list(list(Node.t))) => Node.t;
/* The first rows of the table, and how many more there are, in `max_rows` lines
   with the header. It is as wide as the whole table. `row` draws one row;
   `widths` are the rows' `column_widths`. */
let table_preview:
  (
    ~max_rows: int,
    ~widths: list(int),
    ~header_cells: list(Node.t),
    ~row: list(Exp.t) => list(Node.t),
    list(list(Exp.t))
  ) =>
  Node.t;

/* --- Splice Cells --- */

/* Wrap every cell value of a table-literal segment in a splice (piece
 * level, preserving formatting and ids; idempotent). None if the
 * syntax isn't a list literal of parenthesized tuples. */
let splice_table_cells: Base.segment => option(Base.segment);

/* A segment's leading and trailing secondary, and what is between. */
let split_outer_secondary:
  Base.segment => (Base.segment, Base.segment, Base.segment);

/* A field's segment split after its top-level `label =`, if it has one. */
let split_at_label_sep: Base.segment => option((Base.segment, Base.segment));

/* Each comma-separated group of a segment, mapped. */
let map_comma_groups:
  (Base.segment => Base.segment, Base.segment) => Base.segment;

/* The id of the outermost splice term in a cell expression, if any. */
let first_splice_id: Exp.t => option(Id.t);

/* --- Table Parsing --- */

type table_data = (list(option(string)), list(list(Exp.t)));
let parse_table: Exp.t => option(table_data);
