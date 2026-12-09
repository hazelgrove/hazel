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

/* The name a program uses for the builtin. */
let to_string: t => string;

/* Inverse of to_string. A name can parse to a variant with no
   implementation (e.g. poly_eq, int_of_int); Builtins.fn_of is None there. */
let of_string: string => option(t);
