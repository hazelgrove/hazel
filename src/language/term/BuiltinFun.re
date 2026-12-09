/* The builtin functions a BuiltinFun term can name. Programs refer to a
   builtin by its string name (to_string), which is how it is bound in the
   initial context; everything after elaboration refers to it by this type.
   Builtins.fn_of maps each to its implementation. */

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type num_fn =
  | IsFinite
  | IsInfinite
  | IsNan
  | Abs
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

/* Each is named string_<name>. */
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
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
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type labels_fn =
  | GroupByLabel
  | ToLvs
  | FromLvs
  | ProjectLabels
  | SelectLabels
  | OmitLabels
  | OmitAllLabels;

/* Each is named color_<name>. */
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type color_fn =
  | Lighten
  | Darken
  | Saturate
  | Rotate
  | WithLightness
  | Fade
  | Lightness
  | Mix;

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type t =
  | Print
  | Fst
  | Snd
  | InvertOrd
  | Num(num_fn)
  | String(string_fn)
  | Labels(labels_fn)
  | Color(color_fn)
  /* A binary operator as a function, e.g. int_plus. */
  | Op(Operators.op_bin)
  /* Convert(from, to_), e.g. Convert(Float, Int) is int_of_float. */
  | Convert(Atom.cls, Atom.cls)
  /* Compare(cls), e.g. int_compare, returning an Ord. */
  | Compare(Atom.cls)
  /* Mod(cls), e.g. int_mod: the remainder, an error when dividing by zero. */
  | Mod(Atom.cls);

let num_name: num_fn => string =
  fun
  | IsFinite => "is_finite"
  | IsInfinite => "is_infinite"
  | IsNan => "is_nan"
  | Abs => "abs"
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
  | FloatClamp => "float_clamp";

let string_name: string_fn => string =
  fun
  | Length => "length"
  | Trim => "trim"
  | Escaped => "escaped"
  | Unescaped => "unescaped"
  | Uppercase => "uppercase"
  | Lowercase => "lowercase"
  | Capitalize => "capitalize"
  | Uncapitalize => "uncapitalize"
  | Join => "join"
  | Sub => "sub"
  | Split => "split"
  | Match => "match"
  | Replace => "replace"
  | Search => "search";

let labels_name: labels_fn => string =
  fun
  | GroupByLabel => "group_by_label"
  | ToLvs => "to_lvs"
  | FromLvs => "from_lvs"
  | ProjectLabels => "project_labels"
  | SelectLabels => "select_labels"
  | OmitLabels => "omit_labels"
  | OmitAllLabels => "omit_all_labels";

let color_name: color_fn => string =
  fun
  | Lighten => "lighten"
  | Darken => "darken"
  | Saturate => "saturate"
  | Rotate => "rotate"
  | WithLightness => "with_lightness"
  | Fade => "fade"
  | Lightness => "lightness"
  | Mix => "mix";

let to_string: t => string =
  fun
  | Print => "print"
  | Fst => "fst"
  | Snd => "snd"
  | InvertOrd => "invert_ord"
  | Num(f) => num_name(f)
  | String(f) => "string_" ++ string_name(f)
  | Labels(f) => labels_name(f)
  | Color(f) => "color_" ++ color_name(f)
  | Op(op) => Operators.op_name(op)
  | Convert(from, to_) =>
    Atom.cls_string_lower(to_) ++ "_of_" ++ Atom.cls_string_lower(from)
  | Compare(cls) => Atom.cls_string_lower(cls) ++ "_compare"
  | Mod(cls) => Atom.cls_string_lower(cls) ++ "_mod";

let of_string = (name: string): option(t) =>
  List.find(all, ~f=b => String.equal(to_string(b), name));
