/* The builtin functions a BuiltinFun term can name. Programs refer to a
   builtin by its string name (to_string), which is how those in_scope are
   bound in the initial context; everything after elaboration refers to it by
   this type. Builtins.fn_of maps each to its implementation. */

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
type labels_fn =
  | GroupByLabel
  | ToLvs
  | FromLvs
  | ProjectLabels
  | SelectLabels
  | OmitLabels
  | OmitAllLabels;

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
type html_fn =
  | AttrMap
  | HtmlMap;

/* What html_fn puts in an event handler, to map its reply: a message, or a
   custom event's whole response. */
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

/* The name a program uses for the builtin. */
let to_string: t => string;

/* Inverse of to_string. */
let of_string: string => option(t);

/* Whether the initial context binds the builtin. The others are made only
   during evaluation, and no program can write their names. */
let in_scope: t => bool;
