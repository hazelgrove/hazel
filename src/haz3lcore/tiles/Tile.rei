include (module type of Base);
exception Ambiguous_molds;
exception Invalid_mold;
exception Empty_tile;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = tile;
let label: t => FormLabel.t;
let mold: t => Mold.t;
let has_label: (t, FormLabel.t) => bool;
let arity: t => int;
let token: (t, int) => Token.t;
let single_token: t => option(Token.t);
let has_label_of: (t, Form.family) => bool;
let is_comma: t => bool;
let is_case_rule: t => bool;
let is_case: t => bool;
let is_semi: t => bool;
let is_dot: t => bool;
let is_tuple_label_eq: t => bool;
let is_paren_shaped: t => bool;
let is_empty_tuple_shaped: t => bool;
let is_explicit_hole: t => bool;
let is_multidelimiter: t => bool;
let ends_with_in: t => bool;
let ends_with_end: t => bool;
let is_definition_form: t => bool;
let is_prefix_arrow_form: t => bool;
let is_body_introducing_shard: t => bool;
let is_complete: t => bool;
let l_shard: tile => int;
let r_shard: tile => int;
let has_end: (Util.Direction.t, tile) => bool;
let nibs: t => (Nib.t, Nib.t);
let shapes: t => (Nib.Shape.t, Nib.Shape.t);
let has_concave_left_nib: t => bool;
let to_piece: tile => piece;
/* The tile with these children: the tile itself when each is the same object
   as the child it has. */
let with_children: (list(segment), t) => t;
/* Maps the children, and returns the tile itself when every child comes back
   as the same object. */
let map_children: (segment => segment, t) => t;
let sorted_children: t => list((Sort.t, segment));
let contained_children: t => list((t, Base.segment, t));
let shard_of: (t, int) => t;
let split_shards: (Util.Id.t, Form.t, Sort.t, list(int)) => list(tile);
let left_missing_shards: t => list(t);
let right_missing_shards: t => list(t);
let missing_shard_indices: t => list(int);
let missing_shards: t => list(t);
let child_index_before: (t, int) => int;
let effective_label: t => list(string);
let disassemble: t => segment;
let reassemble: Util.Aba.t(t, segment) => t;
let pop_l: t => (piece, segment);
let pop_r: t => (segment, piece);
