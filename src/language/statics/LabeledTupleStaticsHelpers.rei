module Map = StaticsBase.Map;
module Info = StaticsBase.Info;
/* A tuple entry's label: the errors on it, and the label its entry has
   in the tuple's type, as written. None leaves the entry unlabeled there:
   only an explicitly unlabeled entry. */
let check_label:
  (
    ~expected_labels: option(list(string)),
    ~duplicate_labels: list(string),
    Label.t
  ) =>
  (list(Mark.t), option(Label.t));
/* The known labels of the product [ana], if it is one */
let labels_of_ana: (Ctx.t, Typ.t) => option(list(string));
/* The labels a tuple with the written [labels], analyzed against [ana],
   may have, if they are known; None when an open entry of [ana] may take
   them, or [ana] is not a product. */
let expected_labels_of_ana:
  (Ctx.t, Typ.t, ~labels: list(string)) => option(list(string));
let shape_mismatch_message:
  (Ctx.t, ~ana: Typ.t, ~syn: Typ.t) => option(string);
let apply_inferred_label_exp:
  (~inferred_label: option(string), Info.exp, Map.t) => (Info.exp, Map.t);
let apply_inferred_label_pat:
  (~inferred_label: option(string), Info.pat, Map.t) => (Info.pat, Map.t);
