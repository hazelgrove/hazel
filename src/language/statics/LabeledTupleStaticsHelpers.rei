module Map = StaticsBase.Map;
module Info = StaticsBase.Info;
let decompose_label_mode: (Ctx.t, Typ.t) => (Typ.t, Typ.t);
/* What stands in the label position of a TupLabel. */
type label_position =
  | LabelName(string)
  | LabelHole
  | NotALabel;
let exp_label_position: Exp.t => label_position;
let pat_label_position: Pat.t => label_position;
let validate_label_name:
  (
    ~name: string,
    ~expected_labels: option(list(string)),
    ~duplicate_labels: list(string)
  ) =>
  (Typ.t, list(Mark.t), bool);
let tup_label_type:
  (~lab_name: option(string), ~label_is_empty_hole: bool, Typ.t) => Typ.t;
let singleton_type: (LabeledTuple.label, Typ.t) => Typ.t;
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
let lifting_entry: (Ctx.t, Typ.t) => option((LabeledTuple.label, Typ.t));
let expected_labels_of_ana: (Ctx.t, Typ.t) => option(list(string));
let shape_mismatch_message:
  (~written_size: int=?, Ctx.t, ~ana: Typ.t, ~syn: Typ.t) => option(string);
let label_error_explains_misfit:
  (
    Ctx.t,
    ~ana: Typ.t,
    ~expected_labels: option(list(string)),
    ~entries: list('a),
    ~syn_tys: list(Typ.t)
  ) =>
  bool;
let match_entries:
  (
    Ctx.t,
    ~match_tup_label: 'a => option((string, 'a)),
    ~label: (string, (option(string), 'a)) => (option(string), 'a),
    ~expected_labels: option(list(string)),
    Typ.t,
    list('a)
  ) =>
  (list((option(string), 'a)), list(Typ.t), bool);
let expand_duplicate_labels:
  (
    ~match_tup_label: 'a => option((string, 'b)),
    ~unique_duplicates: list(string),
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
    ~malformed_labels: list(Any.t),
    list(Typ.t)
  ) =>
  (Typ.t, list(Mark.t));
let apply_inferred_label_exp:
  (~inferred_label: option(string), Info.exp, Map.t) => (Info.exp, Map.t);
let apply_inferred_label_pat:
  (~inferred_label: option(string), Info.pat, Map.t) => (Info.pat, Map.t);
