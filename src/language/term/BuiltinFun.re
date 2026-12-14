open Util;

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
  | Op(Operators.op_bin_atom)
  /* A conversion, e.g. Convert(IntOfFloat) is int_of_float. */
  | Convert(Atom.conversion)
  /* Compare(cls), e.g. int_compare, returning an Ord. */
  | Compare(Atom.comparable_cls)
  /* Mod(cls), e.g. int_mod: the remainder, an error when dividing by zero. */
  | Mod(Atom.num_cls);

/* Each builtin's name is its constructor's in snake_case, under its group's
   prefix. Renaming a constructor renames the builtin programs call. */
let to_string: t => string =
  fun
  | (Print | Fst | Snd | InvertOrd) as f => StringUtil.snake_case(show(f))
  | Num(f) => StringUtil.snake_case(show_num_fn(f))
  | String(f) => "string_" ++ StringUtil.snake_case(show_string_fn(f))
  | Labels(f) => StringUtil.snake_case(show_labels_fn(f))
  | Color(f) => "color_" ++ StringUtil.snake_case(show_color_fn(f))
  | Op(op) => Operators.op_name(op)
  | Convert(c) => {
      let (from, to_) = Atom.classes_of_conversion(c);
      Atom.cls_string_lower(to_) ++ "_of_" ++ Atom.cls_string_lower(from);
    }
  | Compare(cls) =>
    Atom.cls_string_lower(Atom.cls_of_comparable_cls(cls)) ++ "_compare"
  | Mod(cls) => Atom.cls_string_lower(Atom.cls_of_num_cls(cls)) ++ "_mod";

let of_string = (name: string): option(t) =>
  List.find(all, ~f=b => String.equal(to_string(b), name));
