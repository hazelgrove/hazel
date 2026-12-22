module Map = StaticsBase.Map;
module Info = StaticsBase.Info;
let decompose_label_mode: (Ctx.t, Typ.t) => (Typ.t, Typ.t);
/* What an expression written as a label is. `Missing` is an empty hole. `_`
   is `Malformed`: a labeled entry `_=e` is explicitly unlabeled and has a rule
   of its own, and nowhere else can a `_` stand for a label. */
type label_form =
  | Name(string)
  | Missing
  | Malformed;
let label_form: Exp.t => label_form;
let malformed_label_elab: (~label: Exp.t, Exp.t) => Exp.t;
let validate_label_name:
  (
    ~name: string,
    ~expected_labels: option(list(string)),
    ~duplicate_labels: list(string)
  ) =>
  (Typ.t, list(Mark.t), bool);
let tup_label_type:
  (~lab_name: option(string), ~label_is_empty_hole: bool, Typ.t) => Typ.t;
let tup_label_syn_type:
  (
    ~lab_name: option(string),
    ~label_invalid: bool,
    ~duplicate_labels: list(string),
    ~value_ty: Typ.t,
    ~label_is_empty_hole: bool,
    ~malformed_source: Any.t
  ) =>
  (Typ.t, list(Mark.t));
let standalone_tup_label_syn_type:
  (
    ~lab_name: option(string),
    ~value_ty: Typ.t,
    ~label_is_empty_hole: bool,
    ~malformed_source: Any.t
  ) =>
  (Typ.t, list(Mark.t));
let expected_labels_of_ana: (Ctx.t, Typ.t) => option(list(string));
let shape_mismatch_message:
  (Ctx.t, ~ana: Typ.t, ~syn: Typ.t) => option(string);
let expand_duplicate_labels:
  (
    ~match_tup_label: 'a => option((string, 'b)),
    ~unique_duplicates: list(string),
    list('a)
  ) =>
  list(string);
let compute_invalid_labels:
  (
    ~match_tup_label: 'a => option((string, 'b)),
    ~expected_labels: option(list(string)),
    list('a)
  ) =>
  list(string);
let collect_malformed_labels:
  (
    ~has_tup_label: 'info => bool,
    ~get_marks: 'info => list(Mark.t),
    list('info)
  ) =>
  list(Any.t);
let tuple_syn_type:
  (
    ~duplicate_labels: list(string),
    ~invalid_labels: list(string),
    ~malformed_labels: list(Any.t),
    list(Typ.t)
  ) =>
  (Typ.t, list(Mark.t));
let apply_inferred_label_exp:
  (~inferred_label: option(string), Info.exp, Map.t) => (Info.exp, Map.t);
let apply_inferred_label_pat:
  (~inferred_label: option(string), Info.pat, Map.t) => (Info.pat, Map.t);
