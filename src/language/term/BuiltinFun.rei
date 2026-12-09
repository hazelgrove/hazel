/* The builtin functions a BuiltinFun term can name. Programs refer to a
   builtin by its string name (to_string), which is how it is bound in the
   initial context; everything after elaboration refers to it by this type. */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Print
  /* numbers */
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
  | FloatClamp
  /* strings */
  | StringLength
  | StringTrim
  | StringEscaped
  | StringUnescaped
  | StringUppercase
  | StringLowercase
  | StringCapitalize
  | StringUncapitalize
  | StringJoin
  | StringSub
  | StringSplit
  | StringMatch
  | StringReplace
  | StringSearch
  /* pairs and labeled tuples */
  | Fst
  | Snd
  | GroupByLabel
  | ToLvs
  | FromLvs
  | ProjectLabels
  | SelectLabels
  | OmitLabels
  | OmitAllLabels
  /* Ord */
  | InvertOrd
  /* colors */
  | ColorLighten
  | ColorDarken
  | ColorSaturate
  | ColorRotate
  | ColorWithLightness
  | ColorFade
  | ColorLightness
  | ColorMix
  /* A binary operator as a function, e.g. int_plus. */
  | Op(Operators.op_bin)
  /* Convert(from, to_), e.g. Convert(Float, Int) is int_of_float. */
  | Convert(Atom.cls, Atom.cls)
  /* Compare(cls), e.g. int_compare, returning an Ord. */
  | Compare(Atom.cls)
  /* Mod(cls), e.g. int_mod: the remainder, an error when dividing by zero. */
  | Mod(Atom.cls);

/* Every builtin, each once. */
let all: list(t);

/* The name a program uses for the builtin. */
let to_string: t => string;

/* Inverse of to_string on all: None for any name that is not a builtin. */
let of_string: string => option(t);
