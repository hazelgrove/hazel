type t = {
  map: Statics.Map.t,
  term: Exp.t,
  ctx: Ctx.t,
};
type node = (Id.t, Slicer.side);
type labelled = {
  tuple: Id.t,
  marks: list(Id.t),
  value: Id.t,
};
let labelled_entries: StaticsBase.Info.t => list(labelled);
let marked_entry: (Statics.Map.t, Id.t) => option(labelled);
let trace: (~ana: Typ.t=?, Ctx.t, Exp.t) => t;
let of_map: Statics.Map.t => option(t);
let view: (t, node) => option(Typ.t);
let mismatched: (Statics.Map.t, Id.t) => bool;
let is_item: StaticsBase.Info.t => bool;
let item: (Statics.Map.t, Id.t) => bool;
type sugar =
  | Function(list(Id.t))
  | Ascription(Id.t);
let hosts_of: (Statics.Map.t, StaticsBase.Info.t) => list(Id.t);
let within: (Statics.Map.t, ~outer: Id.t, Id.t) => bool;
let exports: Statics.Map.t => Id.Map.t(Id.t);
type quantifier = {
  named_by: Id.t,
  shape: option(Id.t),
  binders: list(Id.t),
  copies: list((Id.t, list(Id.t))),
  uses: list((Id.t, Id.t)),
  mentions: list((Id.t, Id.t)),
  within: list((Id.t, list(Id.t))),
  checked_against: option(Id.t),
};
let quantifiers: Statics.Map.t => list(quantifier);
let at_written: (Id.Map.t(Id.t), Id.Set.t) => Id.Set.t;
let quantified_in: (Typ.t, Typ.t) => Id.Set.t;
let with_named_binders: (Statics.Map.t, Id.Set.t) => Id.Set.t;
let with_quantifiers:
  (
    list(quantifier),
    ~checked: Id.t => bool,
    ~whole: Typ.t,
    ~query: Typ.t,
    Id.Set.t
  ) =>
  Id.Set.t;
let bound_ids: Pat.t => list(Id.t);
type definition = {
  def: Exp.t,
  ids: list(Id.t),
};
type definitions = Id.Map.t(definition);
let unannotated_definitions: Statics.Map.t => definitions;
let rests_on_itself: (Statics.Map.t, definitions, ~case: Id.t, Id.t) => bool;
type own_typing = {
  whole: Id.t,
  parts: list((option(int), list(Id.t))),
  within: list(Id.t),
};
let own_typings: (Statics.Map.t, definitions) => list(own_typing);
let own_typing_uses: (list(own_typing), ~expected: Id.t => Typ.t) => Id.Set.t;
let binders_signed:
  (Statics.Map.t, list(quantifier), ~queried: Id.Set.t, Id.Set.t) => Id.Set.t;
let given_label: (Statics.Map.t, Id.t) => bool;
let takes_label: (Statics.Map.t, Id.t) => bool;
type label_evidence = {
  written: bool,
  expecting: Id.t,
  expected: Typ.t,
  annotation: option(Id.Set.t),
  decides: list(Id.t),
  evidence: list((Id.t, Typ.t)),
};
let label_evidence: Statics.Map.t => list(label_evidence);
let path_to_label: (Statics.Map.t, Id.t) => list(Id.t);
let label_passed_from: (Statics.Map.t, Id.t) => Id.t;
let ctx_at: (t, Id.t) => Ctx.t;
let shaped_for: (t, node, Typ.t) => Typ.t;
let oriented: (t, node, Typ.t) => Typ.t;
let slicer: (t, node) => Slicer.fn;
let ancestors_closed: (Statics.Map.t, Id.Set.t) => Id.Set.t;
let without_idle_items: (Statics.Map.t, ~probe: Id.t, Id.Set.t) => Id.Set.t;
let without_idle_binders:
  (Statics.Map.t, ~probe: Id.t, ~signed: Id.t => bool, Id.Set.t) => Id.Set.t;
let present_order: (~holes: bool=?, Exp.t) => list(Id.t);
let present_ids: Exp.t => Id.Set.t;
let written_ids: Exp.t => Id.Set.t;
let is_module: (Statics.Map.t, Id.t) => bool;
let at_arms: (Statics.Map.t, Id.t, TypSlice.t) => TypSlice.t;
let branch_leaves: (Statics.Map.t, Id.t) => list((Id.t, Typ.t));
let member_values: Exp.t => list((string, Exp.t));
type nested_clash = {
  clashing: list(Id.t),
  met: list((Id.t, Typ.t)),
  evidence: list((node, Typ.t)),
};
let nested_clashes:
  (Statics.Map.t, ~joined: Typ.t, Id.t) => list(nested_clash);
let value_leaves_of: (Statics.Map.t, Id.t) => list(Exp.t);
let shown: (Exp.t, ~kept: Id.Set.t) => bool;
let type_shown: (Statics.Map.t, Exp.t, ~kept: Id.Set.t) => Typ.t;
let label_names: (Statics.Map.t, Id.Set.t) => list(string);
let member_names: (Statics.Map.t, Id.Set.t) => list(string);
let gives_value: (Statics.Map.t, ~host: Id.t, Id.t) => bool;
let labels_of_kept_entries:
  (Statics.Map.t, ~arm: Id.t, ~asked: Typ.t, Id.Set.t) => Id.Set.t;
let labels_of_shaped_entries:
  (Statics.Map.t, ~asked: list(string), Id.Set.t) => Id.Set.t;
let names_around_type: (Statics.Map.t, Id.t) => Id.Set.t;
type shared_arity = {
  applied: (~asked: list(Id.t), Id.Set.t) => bool,
  shells: Id.Set.t,
};
let shared_arities: Statics.Map.t => list(shared_arity);
let with_shared_arities:
  (list(shared_arity), ~asked: list(Id.t), Id.Set.t) => Id.Set.t;
let unlike_kept_parts:
  (Statics.Map.t, ~arms: list(Id.t), Id.Set.t) => Id.Set.t;
let unknown_once_sliced: (Statics.Map.t, Id.t) => bool;
let label_decided: (Statics.Map.t, list(Id.t)) => list(Id.t);
let annotated_module: (Statics.Map.t, Id.t) => bool;
let module_of_items: (Statics.Map.t, Id.t) => option(Id.t);
let without_own_parts: (Statics.Map.t, ~probe: Id.t, Id.Set.t) => Id.Set.t;
type signing = {
  signed: Id.t,
  items: list(Id.t),
  names: list(string),
  collapses: bool,
  untyped: list(string),
  named_by: Id.Set.t,
  carried_by: Id.Set.t,
  signature: list(Id.Set.t),
};
let signings:
  (Statics.Map.t, ~asking: (node, Typ.t) => Id.Set.t) => list(signing);
let lone_names:
  (list(signing), ~written: Id.Set.t, ~expected: Id.t => bool, Id.Set.t) =>
  Id.Set.t;
let lone_signature_names:
  (Statics.Map.t, list(signing), ~asked: Id.t => bool, Id.Set.t) => Id.Set.t;
let named_entries:
  (
    Statics.Map.t,
    list(signing),
    ~named: signing => list(string),
    Id.Set.t
  ) =>
  Id.Set.t;
let omitted_of: (Statics.Map.t, Id.Set.t) => Id.Set.t;
let module_sources:
  (Statics.Map.t, ~annotated: bool, ~expected: bool=?, unit, Typ.t) => bool;
let naming_entries: (~is_module: Typ.t => bool, Typ.t, Typ.t) => Typ.t;
let only_names: (~is_module: Typ.t => bool, Typ.t, Typ.t) => Typ.t;
let untyped_items: t => list((Id.t, Id.Set.t));
type claim = {
  claims_slot: int,
  own_marks: Id.Set.t,
  expected_label: Id.Set.t,
  expected_by: lazy_t(Id.Set.t),
  names_slot: bool,
};
type placement =
  | In_its_type
  | Checked_there;
type shifted = {
  tuple: Id.t,
  value: Id.t,
  at: int,
  slot: int,
  own_claim: option(claim),
  expected: list(TypGap.entry),
  expected_labels: list(Id.Set.t),
  slot_types: list(Id.Set.t),
  written: list(Slicer.written_entry),
  claims: list(option(claim)),
};
let shifted_entries:
  (Statics.Map.t, ~asking: (node, Typ.t) => Id.Set.t) => list(shifted);
let placing_labels:
  (
    list(shifted),
    ~asks_slot: (~named: bool, Id.t, int) => bool,
    ~expects: Id.t => bool,
    Id.Set.t
  ) =>
  Id.Set.t;
let labels_settling_order:
  (Statics.Map.t, list(shifted), ~meets: list(list(Id.t)), Id.Set.t) =>
  Id.Set.t;
type checked_label = {
  checked: Id.t,
  label: Id.Set.t,
  other_type: Id.Set.t,
  other_label: Id.Set.t,
};
let checked_labels: Statics.Map.t => list(checked_label);
let labels_agreeing: (list(checked_label), Id.Set.t) => Id.Set.t;
let idle_items: (list((Id.t, Id.Set.t)), Id.Set.t) => Id.Set.t;
let is_label: StaticsBase.Info.t => bool;
let with_holders: (Statics.Map.t, Id.Set.t) => Id.Set.t;
let written_labels: t => list((Id.t, Id.t));
let lone_entry: (Statics.Map.t, Id.t) => bool;
let label_holders: (Statics.Map.t, Id.t) => list(Id.t);
let recursion_heads: (Statics.Map.t, Id.t) => list(Id.t);
let joint_recursions: Statics.Map.t => Id.Map.t(list(Id.t));
let with_joint_recursions: (Id.Map.t(list(Id.t)), Id.Set.t) => Id.Set.t;
let structural:
  (Statics.Map.t, ~kept: Id.Set.t, ~asked: Id.Set.t, Id.Set.t) => Id.Set.t;
let requantified_fixes: (Statics.Map.t, Id.Set.t) => list((Id.t, Typ.t));
