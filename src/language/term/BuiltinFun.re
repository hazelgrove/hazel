/* The builtin functions a BuiltinFun term can name. Programs refer to a
   builtin by its string name (to_string), which is how those in_scope are
   bound in the initial context; everything after elaboration refers to it by
   this type. Builtins.fn_of maps each to its implementation. */

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type num_fn =
  | IsFinite
  | IsInfinite
  | IsNan
  | AbsInt
  | AbsFloat
  | Ceil
  | Floor
  | Exp
  | Log
  | Log10
  | Sqrt
  | Sin
  | Cos
  | Tan
  | Asin
  | Acos
  | Atan
  | Monus
  | Round
  | FloatMin
  | FloatMax
  | FloatClamp;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type string_fn =
  | Length
  | Trim
  | Escaped
  | Unescaped
  | Uppercase
  | Lowercase
  | Capitalize
  | Uncapitalize
  | Join
  | Sub
  | Split
  | Match
  | Replace
  | Search;

/* Operations on labeled tuples. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type labels_fn =
  | GroupByLabel
  | ToLvs
  | FromLvs
  | ProjectLabels
  | SelectLabels
  | OmitLabels
  | OmitAllLabels;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type color_fn =
  | Lighten
  | Darken
  | Saturate
  | Rotate
  | WithLightness
  | Fade
  | Lightness
  | Mix;

/* Map the messages of a view or of a single attribute. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type html_fn =
  | AttrMap
  | HtmlMap;

/* What html_fn puts in an event handler, to map its reply: a message, or a
   custom event's whole response. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type map_reply_fn =
  | MapMessage
  | MapResponse;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | Print
  | Fst
  | Snd
  | InvertOrd
  | Num(num_fn)
  | String(string_fn)
  | Labels(labels_fn)
  | Color(color_fn)
  | Html(html_fn)
  /* Evaluator-only: see in_scope. */
  | MapReply(map_reply_fn)
  /* A binary operator as a function, e.g. int_plus. */
  | Op(Operators.op_bin_atom)
  /* A conversion, e.g. Convert(IntOfFloat) is int_of_float. */
  | Convert(Atom.conversion)
  /* Compare(cls), e.g. int_compare, returning an Ord. */
  | Compare(Atom.comparable_cls)
  /* Mod(cls), e.g. int_mod: the remainder, an error when dividing by zero. */
  | Mod(Atom.num_cls);

let to_string: t => string =
  fun
  | Print => "print"
  | Fst => "fst"
  | Snd => "snd"
  | InvertOrd => "invert_ord"
  | Num(f) =>
    switch (f) {
    | IsFinite => "is_finite"
    | IsInfinite => "is_infinite"
    | IsNan => "is_nan"
    | AbsInt => "abs_int"
    | AbsFloat => "abs_float"
    | Ceil => "ceil"
    | Floor => "floor"
    | Exp => "exp"
    | Log => "log"
    | Log10 => "log10"
    | Sqrt => "sqrt"
    | Sin => "sin"
    | Cos => "cos"
    | Tan => "tan"
    | Asin => "asin"
    | Acos => "acos"
    | Atan => "atan"
    | Monus => "monus"
    | Round => "round"
    | FloatMin => "float_min"
    | FloatMax => "float_max"
    | FloatClamp => "float_clamp"
    }
  | String(f) =>
    switch (f) {
    | Length => "string_length"
    | Trim => "string_trim"
    | Escaped => "string_escaped"
    | Unescaped => "string_unescaped"
    | Uppercase => "string_uppercase"
    | Lowercase => "string_lowercase"
    | Capitalize => "string_capitalize"
    | Uncapitalize => "string_uncapitalize"
    | Join => "string_join"
    | Sub => "string_sub"
    | Split => "string_split"
    | Match => "string_match"
    | Replace => "string_replace"
    | Search => "string_search"
    }
  | Labels(f) =>
    switch (f) {
    | GroupByLabel => "group_by_label"
    | ToLvs => "to_lvs"
    | FromLvs => "from_lvs"
    | ProjectLabels => "project_labels"
    | SelectLabels => "select_labels"
    | OmitLabels => "omit_labels"
    | OmitAllLabels => "omit_all_labels"
    }
  | Color(f) =>
    switch (f) {
    | Lighten => "color_lighten"
    | Darken => "color_darken"
    | Saturate => "color_saturate"
    | Rotate => "color_rotate"
    | WithLightness => "color_with_lightness"
    | Fade => "color_fade"
    | Lightness => "color_lightness"
    | Mix => "color_mix"
    }
  | Html(f) =>
    switch (f) {
    | AttrMap => "attr_map"
    | HtmlMap => "html_map"
    }
  | MapReply(f) =>
    switch (f) {
    | MapMessage => "$mapMessage"
    | MapResponse => "$mapResponse"
    }
  | Op(op) => Operators.op_name(op)
  | Convert(c) =>
    switch (c) {
    | SIntOfInt => "sint_of_int"
    | NatOfInt => "nat_of_int"
    | FloatOfInt => "float_of_int"
    | BoolOfInt => "bool_of_int"
    | StringOfInt => "string_of_int"
    | IntOfSInt => "int_of_sint"
    | NatOfSInt => "nat_of_sint"
    | FloatOfSInt => "float_of_sint"
    | BoolOfSInt => "bool_of_sint"
    | StringOfSInt => "string_of_sint"
    | IntOfNat => "int_of_nat"
    | SIntOfNat => "sint_of_nat"
    | FloatOfNat => "float_of_nat"
    | BoolOfNat => "bool_of_nat"
    | StringOfNat => "string_of_nat"
    | IntOfFloat => "int_of_float"
    | SIntOfFloat => "sint_of_float"
    | NatOfFloat => "nat_of_float"
    | BoolOfFloat => "bool_of_float"
    | StringOfFloat => "string_of_float"
    | IntOfBool => "int_of_bool"
    | SIntOfBool => "sint_of_bool"
    | NatOfBool => "nat_of_bool"
    | FloatOfBool => "float_of_bool"
    | StringOfBool => "string_of_bool"
    | IntOfString => "int_of_string"
    | SIntOfString => "sint_of_string"
    | NatOfString => "nat_of_string"
    | FloatOfString => "float_of_string"
    | BoolOfString => "bool_of_string"
    }
  | Compare(cls) =>
    switch (cls) {
    | Int => "int_compare"
    | SInt => "sint_compare"
    | Nat => "nat_compare"
    | Float => "float_compare"
    | String => "string_compare"
    }
  | Mod(cls) =>
    switch (cls) {
    | Int => "int_mod"
    | SInt => "sint_mod"
    | Nat => "nat_mod"
    | Float => "float_mod"
    };

let of_string: string => option(t) = {
  let by_name =
    String.Map.of_alist_exn(List.map(all, ~f=f => (to_string(f), f)));
  Map.find(by_name);
};

let in_scope: t => bool =
  fun
  | MapReply(_) => false
  | Print
  | Fst
  | Snd
  | InvertOrd
  | Num(_)
  | String(_)
  | Labels(_)
  | Color(_)
  | Html(_)
  | Op(_)
  | Convert(_)
  | Compare(_)
  | Mod(_) => true;
