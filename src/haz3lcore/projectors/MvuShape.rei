/* Shape detection and direct evaluation for the MVU/HTML runtime. */

/* A labeled-tuple field, name=value. */
let field: (string, Language.DHExp.t) => Language.DHExp.t;
/* Strips evaluator wrappers (Asc, Closure, Parens) from the outermost level. */
let strip_wrappers: Language.DHExp.t => Language.DHExp.t;
/* Substitutes the environments of Closures around a value sampled mid-run. */
let close_value: Language.DHExp.t => Language.DHExp.t;
/* A constructor's name and body; the body is an empty tuple if nullary. */
let of_constructor: Language.DHExp.t => option((string, Language.DHExp.t));
/* `of_constructor`, substituting environments instead of stripping them. */
let of_constructor_closed:
  Language.DHExp.t => option((string, Language.DHExp.t));
/* `of_constructor`, with the body left as it is, Closure wrappers included. */
let of_constructor_raw:
  Language.DHExp.t => option((string, Language.DHExp.t));
let of_string: Language.DHExp.t => option(string);
let of_bool: Language.DHExp.t => option(bool);
let of_int: Language.DHExp.t => option(int);
let of_float: Language.DHExp.t => option(float);
let of_list: Language.DHExp.t => option(list(Language.DHExp.t));
let of_tuple: Language.DHExp.t => option(list(Language.DHExp.t));
let of_string_list: Language.DHExp.t => option(list(string));
let of_pair: Language.DHExp.t => option((string, string));
let of_string_bool_pair: Language.DHExp.t => option((string, bool));
/* Evaluates without elaboration or statics. */
let evaluate: Language.DHExp.t => Language.DHExp.t;
/* `evaluate`, with exceptions caught. */
let safe_evaluate: Language.DHExp.t => result(Language.DHExp.t, string);
let is_function: Language.DHExp.t => bool;
/* App shape: the Elm-style (init_model, update, view, subs). */
type app_kind =
  | ElmApp(
      Language.DHExp.t,
      Language.DHExp.t,
      Language.DHExp.t,
      Language.DHExp.t,
    );
/* A labeled tuple element, name=value. */
let of_field: Language.DHExp.t => option((string, Language.DHExp.t));
let detect_app_kind: Language.DHExp.t => option(app_kind);
let looks_like_mvu_app: Language.DHExp.t => bool;
let is_html_constructor: string => bool;
/* Whether a value is HTML; a typed constructor counts by its type. */
let is_html: Language.DHExp.t => bool;
/* Whether a value is finished all the way down, function bodies aside. */
let is_settled: Language.DHExp.t => bool;
/* Whether a model carries no captured environment, so can be serialized. */
let is_checkpointable: Language.DHExp.t => bool;
let serialize_model: Language.DHExp.t => option(string);
let deserialize_model: string => option(Language.DHExp.t);
/* A checkpointed model with its rendered html, if the view accepts it. */
let restore_model:
  (~view_fn: Language.DHExp.t, string) =>
  option((Language.DHExp.t, Language.DHExp.t));
