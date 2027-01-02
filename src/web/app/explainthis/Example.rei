let mk_monotile:
  (Haz3lcore.Form.family, Haz3lcore.Sort.t) => Haz3lcore.Piece.t;
let cons_exp: unit => Haz3lcore.Piece.t;
let list_concat_exp: unit => Haz3lcore.Piece.t;
let tuple_extension_exp: unit => Haz3lcore.Piece.t;
let cons_pat: unit => Haz3lcore.Piece.t;
let seq: unit => Haz3lcore.Piece.t;
let operand: (Haz3lcore.Sort.t, Language.Token.t) => Haz3lcore.Piece.t;
let operator: (Haz3lcore.Sort.t, Language.Token.t) => Haz3lcore.Piece.t;
let exp: Language.Token.t => Haz3lcore.Piece.t;
let pat: Language.Token.t => Haz3lcore.Piece.t;
let hyp: Language.Token.t => Haz3lcore.Piece.t;
let typ: Language.Token.t => Haz3lcore.Piece.t;
let tpat: Language.Token.t => Haz3lcore.Piece.t;
let label: Language.Token.t => Haz3lcore.Piece.t;
let mk_list_exp: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_list_pat: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_list_typ: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_poly: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_rec: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let arrow: unit => Haz3lcore.Piece.t;
let unary_minus: unit => Haz3lcore.Piece.t;
let unary_not: unit => Haz3lcore.Piece.t;
let plus: unit => Haz3lcore.Piece.t;
let minus: unit => Haz3lcore.Piece.t;
let times: unit => Haz3lcore.Piece.t;
let power: unit => Haz3lcore.Piece.t;
let divide: unit => Haz3lcore.Piece.t;
let equals: unit => Haz3lcore.Piece.t;
let not_equals: unit => Haz3lcore.Piece.t;
let lt: unit => Haz3lcore.Piece.t;
let lte: unit => Haz3lcore.Piece.t;
let gt: unit => Haz3lcore.Piece.t;
let gte: unit => Haz3lcore.Piece.t;
let fplus: unit => Haz3lcore.Piece.t;
let fminus: unit => Haz3lcore.Piece.t;
let ftimes: unit => Haz3lcore.Piece.t;
let fpower: unit => Haz3lcore.Piece.t;
let fdivide: unit => Haz3lcore.Piece.t;
let fequals: unit => Haz3lcore.Piece.t;
let fnot_equals: unit => Haz3lcore.Piece.t;
let flt: unit => Haz3lcore.Piece.t;
let flte: unit => Haz3lcore.Piece.t;
let fgt: unit => Haz3lcore.Piece.t;
let fgte: unit => Haz3lcore.Piece.t;
let sconcat: unit => Haz3lcore.Piece.t;
let logical_and: unit => Haz3lcore.Piece.t;
let logical_or: unit => Haz3lcore.Piece.t;
let comma_exp: unit => Haz3lcore.Piece.t;
let comma_pat: unit => Haz3lcore.Piece.t;
let comma_typ: unit => Haz3lcore.Piece.t;
let pipeline: unit => Haz3lcore.Piece.t;
let labeled_exp: unit => Haz3lcore.Piece.t;
let labeled_pat: unit => Haz3lcore.Piece.t;
let labeled_typ: unit => Haz3lcore.Piece.t;
let dot_typ: unit => Haz3lcore.Piece.t;
let ascription_exp: unit => Haz3lcore.Piece.t;
let deferral: unit => Haz3lcore.Piece.t;
let typeann: unit => Haz3lcore.Piece.t;
let mk_typfun: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_typabs: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_ap_typ: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_ap_tpat: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_fun: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_ap_exp_typ: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_fix: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_ap_exp: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_ap_pat: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_let: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_use: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_tyalias: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_if: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_test: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_hinted_test: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_case: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_rule: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_hide: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_eval: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_pause: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_debug: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_theorem: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let mk_forall: list(list(Haz3lcore.Piece.t)) => Haz3lcore.Piece.t;
let linebreak: unit => Haz3lcore.Piece.piece;
let space: unit => Haz3lcore.Piece.piece;
let mk_example: string => lazy_t(Haz3lcore.Segment.t);
let abbreviate: string => string;
let code_string_lit: string => string;
let multiline_class: string;

/* [n] placeholder type patterns (`tpat_list`) or types (`typ_list`) named
   after [name] (`a`, or `a1`, `a2`, … for more than one), separated by
   commas; returns the segment and the placeholders. */
let tpat_list:
  (string, int) => (Haz3lcore.Segment.t, list(Haz3lcore.Piece.t));
let typ_list:
  (string, int) => (Haz3lcore.Segment.t, list(Haz3lcore.Piece.t));

/* Colorings pairing placeholders with the terms they stand for, as far
   as both lists go. */
let zip_colorings:
  (list(Haz3lcore.Piece.t), list(Haz3lcore.Id.t)) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));

/* Links labelled with the names they stand for, `a` and `b`. */
let named_links: list((string, Haz3lcore.Id.t)) => string;

/* `[*label*](id)` for one item, or `[*label 1*](id1) and
   [*label 2*](id2)` for several. */
let links: (string, list(Haz3lcore.Id.t)) => string;

let number: (Haz3lcore.Sort.t, string) => Haz3lcore.Piece.piece;
let literal_text: (~ctx: Language.Ctx.t, Language.Any.t) => string;
