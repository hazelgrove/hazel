/* The builtin functions a BuiltinFun term can name. Programs refer to a
   builtin by its string name (to_string), which is how it is bound in the
   initial context; everything after elaboration refers to it by this type. */

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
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

let to_string: t => string =
  fun
  | Print => "print"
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
  | FloatClamp => "float_clamp"
  | StringLength => "string_length"
  | StringTrim => "string_trim"
  | StringEscaped => "string_escaped"
  | StringUnescaped => "string_unescaped"
  | StringUppercase => "string_uppercase"
  | StringLowercase => "string_lowercase"
  | StringCapitalize => "string_capitalize"
  | StringUncapitalize => "string_uncapitalize"
  | StringJoin => "string_join"
  | StringSub => "string_sub"
  | StringSplit => "string_split"
  | StringMatch => "string_match"
  | StringReplace => "string_replace"
  | StringSearch => "string_search"
  | Fst => "fst"
  | Snd => "snd"
  | GroupByLabel => "group_by_label"
  | ToLvs => "to_lvs"
  | FromLvs => "from_lvs"
  | ProjectLabels => "project_labels"
  | SelectLabels => "select_labels"
  | OmitLabels => "omit_labels"
  | OmitAllLabels => "omit_all_labels"
  | InvertOrd => "invert_ord"
  | ColorLighten => "color_lighten"
  | ColorDarken => "color_darken"
  | ColorSaturate => "color_saturate"
  | ColorRotate => "color_rotate"
  | ColorWithLightness => "color_with_lightness"
  | ColorFade => "color_fade"
  | ColorLightness => "color_lightness"
  | ColorMix => "color_mix"
  | Op(op) => Operators.op_name(op)
  | Convert(from, to_) =>
    Atom.cls_string_lower(to_) ++ "_of_" ++ Atom.cls_string_lower(from)
  | Compare(cls) => Atom.cls_string_lower(cls) ++ "_compare"
  | Mod(cls) => Atom.cls_string_lower(cls) ++ "_mod";

/* Only the parameterized constructors can name something that is not a
   builtin (e.g. Op(Poly(Equals)), Convert(Int, Int)); the generated lists that
   Builtins registers decide which of their values are. */
let all =
  List.filter(
    all,
    ~f=
      fun
      | Op(op) =>
        List.exists(Operators.builtins, ~f=((o, _)) =>
          Operators.equal_op_bin(o, op)
        )
      | Convert(from, to_) =>
        List.exists(Atom.converter_builtins, ~f=(((f, t), _)) =>
          Atom.equal_cls(f, from) && Atom.equal_cls(t, to_)
        )
      | Compare(cls) =>
        List.exists(Atom.compare_builtins, ~f=((c, _)) =>
          Atom.equal_cls(c, cls)
        )
      | Mod(cls) =>
        List.exists(Atom.mod_builtins, ~f=((c, _)) =>
          Atom.equal_cls(c, cls)
        )
      | _ => true,
  );

let of_string = (name: string): option(t) =>
  List.find(all, ~f=b => String.equal(to_string(b), name));
