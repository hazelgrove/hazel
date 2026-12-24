include (module type of Base);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = piece;
let secondary: Secondary.t => piece;
let tile: tile => piece;
let splice: splice => piece;
let get:
  (
    Secondary.t => 'a,
    Grout.t => 'a,
    tile => 'a,
    projector => 'a,
    splice => 'a,
    t
  ) =>
  'a;
let id: t => Util.Id.t;
let sort: t => (Sort.t, list(Sort.t));
let nibs: t => option((Nib.t, Nib.t));
let nib_sorts: t => (Sort.t, Sort.t);
let pop_l: t => (t, segment);
let pop_r: t => (segment, t);
let disassemble: t => segment;
let shapes: t => option(Nibs.shapes);
let is_convex: t => bool;
let is_space: t => bool;
let is_linebreak: t => bool;
let is_whitespace: t => bool;
let is_grout: t => bool;
let is_secondary: t => bool;
let is_tile: t => option(Tile.t);
let is_projector: t => option(projector);
let is_splice: t => option(splice);
let label: t => option(Label.t);
let is_complete: t => bool;
let replace_id: (Util.Id.t, t) => t;
let is_comma: t => bool;
let is_semi: t => bool;
let is_dot: t => bool;
let is_case_rule: t => bool;
let mk_secondary: (Util.Id.t, string) => piece;
let mk_grout: (~id: Id.t=?, Grout.shape) => t;
let mk_splice: (~id: Id.t=?, segment) => t;
let mk_tile: ((Form.t, Sort.t), list(list(t))) => t;
let is_term: t => bool;
let is_infix_delimiter_op_prefix: t => bool;
let token_of: t => option(Token.t);
let l_shard_of: t => t;
let r_shard_of: t => t;
