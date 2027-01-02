module Fresh = IdTagged.FreshGrammar;
module Ord: {
  let t: Typ.t;
  /* `Ord` by name, for builtin signatures to display */
  let named: Typ.t;
  let lt: Grammar.exp_t(IdTagged.IdTag.t);
  let eq: Grammar.exp_t(IdTagged.IdTag.t);
  let gt: Grammar.exp_t(IdTagged.IdTag.t);
  let lt_pat: Grammar.pat_t(IdTagged.IdTag.t);
  let eq_pat: Grammar.pat_t(IdTagged.IdTag.t);
  let gt_pat: Grammar.pat_t(IdTagged.IdTag.t);
};
module Either: {
  /* `abs a, b -> …`, the type function itself */
  let t: Typ.t;
  /* `Either(?, ?)`, the type at unknown arguments */
  let applied: Typ.t;
  let pat_left: Grammar.pat_t(IdTagged.IdTag.t);
  let pat_right: Grammar.pat_t(IdTagged.IdTag.t);
};
module Option: {
  /* `abs a -> …`, the type function itself */
  let t: Typ.t;
  /* `Option(?)`, the type at an unknown argument */
  let applied: Typ.t;
  let none: Grammar.exp_t(IdTagged.IdTag.t);
  let some: Grammar.exp_t(IdTagged.IdTag.t);
  let pat_none: Grammar.pat_t(IdTagged.IdTag.t);
  let pat_some: Grammar.pat_t(IdTagged.IdTag.t);
  let builtins: list(BuiltinsUtil.hazel_fn);
};
module JSON: {
  let self: Typ.t;
  let t: Typ.t;
};
module Event: {
  type source =
    | Float
    | Int
    | Bool
    | String
    | Points
    | Transfer
    | OfTarget;
  type field = (string, source, string);
  type payload =
    | Position
    | Value
    | Check
    | Paste
    | Record(string, list(field));

  let touch_point: list(field);
  /* The parts of the general event, by their labels. */
  let parts: list((string, payload));
  /* The constructor, the browser's event, and what its handler takes. */
  let named: list((string, string, option(payload)));
};
/* The allowed elements and attributes of what a livelit draws. */
module HTML: {
  type element =
    | Parent(string)
    | Leaf(string)
    | Text
    | Break
    | TextArea
    | Select
    | Option
    | Custom
    | Keyed;
  let elements: list((string, element));
  let t: Typ.t;
  let attr: Typ.t;
};
module Shortcut: {
  let key_mod_typ: Typ.t;
  let chord_typ: Typ.t;
  let typ: Typ.t;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type key_mod =
    | Meta
    | Meta2
    | Ctrl
    | Shift
    | Alt;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type binding =
    | Unbound
    | Bound(list(key_mod), string);
  let canonical_mods: list(key_mod) => list(key_mod);
  let canonical_key: string => string;
  let canonical_chord: string => string;
  let name_of_key_mod: key_mod => string;
  let ctr: string => Exp.t;
  let exp_of_key_mod: key_mod => Exp.t;
  let exp_of_binding: binding => Exp.t;
  let key_mod_of_exp: Exp.t => option(key_mod);
  let binding_of_exp: Exp.t => option(binding);
  let string_of_key_mod: key_mod => string;
  let string_of_chord: (list(key_mod), string) => string;
  let string_of_binding: binding => option(string);
  let symbol: string => string;
  let label_of_chord: string => string;
};
module Color: {
  let self: Typ.t;
  let typ: Typ.t;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Oklch(float, float, float)
    | Fade(t, float)
    | Rgb(int, int, int)
    | Transparent;
  let ctr: string => Exp.t;
  let exp_of: t => Exp.t;
  let of_exp: Exp.t => option(t);
  let num: float => string;
  let to_css: t => string;
  let srgb_of_linear: float => float;
  let linear_of_srgb: float => float;
  let rgb_of_oklch: ((float, float, float)) => (int, int, int);
  let oklch_of_rgb: ((int, int, int)) => (float, float, float);
  let rgb_of_hsv: ((float, float, float)) => (int, int, int);
  let hsv_of_rgb:
    (~like: (float, float, float), (int, int, int)) => (float, float, float);
  let hex_of_oklch: ((float, float, float)) => string;
  let rgb_of_css: string => option((int, int, int));
  let oklch_of_css: string => option((float, float, float));
};
/* A prelude alias entry; PARAMS (default none) give its kind. */
let create_type_alias: (~params: list(TPat.t)=?, string, Typ.t) => Ctx.entry;
let builtins: list(BuiltinsUtil.hazel_fn);
let constructor_entries: list(Ctx.entry);
let of_atom_compare: ((string, Atom.compare_entry)) => BuiltinsUtil.fn;
let invert_ord: BuiltinsUtil.fn;
let ord_builtins: list(BuiltinsUtil.fn);
