module Fresh = IdTagged.FreshGrammar;
let sum_type: list((string, option(Typ.t))) => Typ.t;
module Ord: {
  let t: Typ.t;
  let lt: Grammar.exp_t(IdTagged.IdTag.t);
  let eq: Grammar.exp_t(IdTagged.IdTag.t);
  let gt: Grammar.exp_t(IdTagged.IdTag.t);
  let lt_pat: Grammar.pat_t(IdTagged.IdTag.t);
  let eq_pat: Grammar.pat_t(IdTagged.IdTag.t);
  let gt_pat: Grammar.pat_t(IdTagged.IdTag.t);
};
module Either: {
  let t: Typ.t;
  let pat_left: Grammar.pat_t(IdTagged.IdTag.t);
  let pat_right: Grammar.pat_t(IdTagged.IdTag.t);
};
module Option: {
  let t: Typ.t;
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
  let field: (string, Typ.t) => Typ.t;
  let key: Typ.t;
  let mouse: Typ.t;
};
module HTML: {
  let t: Typ.t;
};
module Shortcut: {
  let key_mod_typ: Typ.t;
  let chord_typ: Typ.t;
  let typ: Typ.t;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type key_mod =
    | Meta
    | Ctrl
    | Shift
    | Alt;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type binding =
    | Unbound
    | Bound(list(key_mod), string);
  let all_key_mods: list(key_mod);
  let name_of_key_mod: key_mod => string;
  let ctr: string => Exp.t;
  let exp_of_key_mod: key_mod => Exp.t;
  let exp_of_binding: binding => Exp.t;
  let key_mod_of_exp: Exp.t => option(key_mod);
  let binding_of_exp: Exp.t => option(binding);
  let string_of_key_mod: key_mod => string;
  let string_of_chord: (list(key_mod), string) => string;
  let string_of_binding: binding => option(string);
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
let create_type_alias: (string, Typ.t) => Ctx.entry;
let builtins: list(BuiltinsUtil.hazel_fn);
let constructor_entries: list(Ctx.entry);
let of_atom_compare: ((string, Atom.compare_entry)) => BuiltinsUtil.fn;
let invert_ord: BuiltinsUtil.fn;
let ord_builtins: list(BuiltinsUtil.fn);
module HtmlModules: {
  let path: (string, string) => Typ.t;
  let homes: list((string, (string, string)));
  let qualify: (~self: string, Typ.t) => Typ.t;
  let member_name: string => string;
  let variants: Typ.t => list((string, option(Typ.t)));
  let mk:
    (~name: string, ~self: string, ~types: list((string, Typ.t))) =>
    BuiltinsUtil.const;
};
let module_builtins: list(BuiltinsUtil.const);
let builtin_module_member: (string, string) => option(Exp.t);
let update_cmd: Typ.t => Typ.t;
let view_cmd: Typ.t => Typ.t;
type cmd_monad =
  | UpdateMonad
  | ViewMonad;
let show_cmd_monad: cmd_monad => string;
let monad_of_typ: Typ.t => option((cmd_monad, Typ.t));
let livelit_expand_typ: (~model: Typ.t, ~expansion: Typ.t) => Typ.t;
let livelit: Typ.t;
let code_of_exp_value:
  (
    ~apply: (DHExp.t, DHExp.t) => option(DHExp.t)=?,
    ~fresh: ref(int)=?,
    DHExp.t
  ) =>
  option(Exp.t);
let unquote_placeholder: int => string;
let fill_quote_name: string;
let fill_quote: BuiltinsUtil.fn;
let splice_ref_typ: Typ.t;
let type_aliases: list((string, Typ.t));
let splice_value_name: string;
let splice_value: BuiltinsUtil.fn;
let foreign_value_name: string;
let foreign_value: BuiltinsUtil.fn;
let monad_ops: list(BuiltinsUtil.const);
