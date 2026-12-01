open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* --- Cell Rendering --- */

let max_column_length: int;
let value_view: (utility, (Sort.t, Segment.t) => Node.t, Exp.t) => Node.t;

/* --- Table Assembly --- */

let row_cells:
  (utility, (Sort.t, Segment.t) => Node.t, list(Exp.t)) => list(Node.t);
/* A row whose cells are printed already */
let printed_row_cells:
  ((Sort.t, Segment.t) => Node.t, list(Segment.t)) => list(Node.t);
let table_view:
  (~header_cells: list(Node.t), ~rows: list(list(Node.t))) => Node.t;

/* --- Table Parsing --- */

/* An elaborated or evaluated table: a list of tuples whose entries all have
   the same labels */
type table_data = (list(option(LabelName.t)), list(list(Exp.t)));
let parse_table: Exp.t => option(table_data);

/* A written one */
module Written: {
  type table_data = (
    list(option(LabelName.t)),
    list(list(SyntaxTerm.Exp.t)),
  );
  let parse_table: SyntaxTerm.Exp.t => option(table_data);
};
