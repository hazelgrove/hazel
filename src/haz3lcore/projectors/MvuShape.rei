let field: (string, Language.TermBase.exp_t) => Language.TermBase.exp_t;
let strip_wrappers: Language.TermBase.exp_t => Language.TermBase.exp_t;
let close_value_uncached: Language.TermBase.exp_t => Language.TermBase.exp_t;
let close_value: Language.TermBase.exp_t => Language.TermBase.exp_t;
let close_value_memo:
  lazy_t(Language.TermBase.exp_t => Language.TermBase.exp_t);
let of_constructor:
  Language.TermBase.exp_t => option((string, Language.TermBase.exp_t));
let of_constructor_closed:
  Language.TermBase.exp_t => option((string, Language.TermBase.exp_t));
let of_constructor_raw:
  Language.TermBase.exp_t => option((string, Language.TermBase.exp_t));
let peel:
  Language.TermBase.exp_t =>
  (
    Language.TermBase.exp_t => Language.TermBase.exp_t,
    Language.TermBase.exp_t,
  );
let of_constructor_open:
  Language.TermBase.exp_t => option((string, Language.TermBase.exp_t));
let of_tuple_open:
  Language.TermBase.exp_t => option(list(Language.TermBase.exp_t));
let of_string: Language.TermBase.exp_t => option(string);
let of_bool: Language.TermBase.exp_t => option(bool);
let of_int: Language.TermBase.exp_t => option(int);
let of_float: Language.TermBase.exp_t => option(float);
let of_list:
  Language.TermBase.exp_t => option(list(Language.TermBase.exp_t));
let of_tuple:
  Language.TermBase.exp_t => option(list(Language.TermBase.exp_t));
let of_string_list: Language.TermBase.exp_t => option(list(string));
let of_pair: Language.TermBase.exp_t => option((string, string));
let of_string_bool_pair: Language.TermBase.exp_t => option((string, bool));
let evaluate: Language.TermBase.exp_t => Language.TermBase.exp_t;
let safe_evaluate:
  Language.TermBase.exp_t => result(Language.TermBase.exp_t, string);
let safe_evaluate_open:
  (~call_memo: Language.CallMemo.t=?, Language.TermBase.exp_t) =>
  result(Language.TermBase.exp_t, string);
let is_function: Language.TermBase.exp_t => bool;
type app_kind =
  | ElmApp(
      Language.TermBase.exp_t,
      Language.TermBase.exp_t,
      Language.TermBase.exp_t,
      Language.TermBase.exp_t,
    );
let of_field:
  Language.TermBase.exp_t => option((string, Language.TermBase.exp_t));
let of_labeled_app: list(Language.TermBase.exp_t) => option(app_kind);
let of_positional_app: list(Language.TermBase.exp_t) => option(app_kind);
let detect_app_kind: Language.TermBase.exp_t => option(app_kind);
let looks_like_mvu_app: Language.TermBase.exp_t => bool;
let variant_names: Language.TermBase.typ_t => list(string);
let html_constructor_names: list(string);
let is_html_constructor: string => bool;
let is_html: Language.TermBase.exp_t => bool;
let is_checkpointable: Language.TermBase.exp_t => bool;
let serialize_model: Language.TermBase.exp_t => option(string);
let deserialize_model: string => option(Language.TermBase.exp_t);
let restore_model:
  (~view_fn: Language.TermBase.exp_t, string) =>
  option((Language.TermBase.exp_t, Language.TermBase.exp_t));
let record_field:
  (Language.TermBase.exp_t, string) => option(Language.TermBase.exp_t);
let record_field_open:
  (Language.TermBase.exp_t, string) => option(Language.TermBase.exp_t);
