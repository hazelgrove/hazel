let term_to_zipper: Language.Exp.t => Zipper.t;
let replace_module_items:
  (Util.Id.t, list(Language.Mod.t), Language.Exp.t) => Language.Exp.t;
let find_module_containing_item:
  (Util.Id.t, Language.Exp.t) =>
  option((Util.Id.t, list(Language.Mod.t), int));
let exp_to_mod_item: string => option(Language.Mod.t);
let delete_item: (list(Language.Mod.t), int) => list(Language.Mod.t);
let replace_item:
  (list(Language.Mod.t), int, Language.Mod.t) => list(Language.Mod.t);
let module_insert:
  (Zipper.t, Util.Id.t, string, Util.Direction.t) => option(Zipper.t);
let find_module_item_id: (Zipper.t, Util.Id.t) => option(Util.Id.t);
let replace_exp_by_id:
  (Util.Id.t, Language.Exp.t => Language.Exp.t, Language.Exp.t) =>
  Language.Exp.t;
let replace_pat_by_id:
  (Util.Id.t, Language.Pat.t, Language.Exp.t) => Language.Exp.t;
let replace_typ_by_id:
  (Util.Id.t, Language.Typ.t, Language.Exp.t) => Language.Exp.t;
let parse_exp: string => option(Language.Exp.t);
let parse_pat: string => option(Language.Pat.t);
let parse_typ: string => option(Language.Typ.t);
type case_arm = (Language.Pat.t, Language.Exp.t);
let parse_case_arm: string => option(case_arm);
let case_delete_arm: (Zipper.t, Util.Id.t) => option(Zipper.t);
let case_insert_arm:
  (Zipper.t, Util.Id.t, string, Util.Direction.t) => option(Zipper.t);
let case_update_arm_body: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let case_update_arm_pattern:
  (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let is_case_arm: (Zipper.t, Util.Id.t) => bool;
let list_delete_element: (Zipper.t, Util.Id.t) => option(Zipper.t);
let list_insert_element:
  (Zipper.t, Util.Id.t, string, Util.Direction.t) => option(Zipper.t);
let list_update_element: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let is_list_element: (Zipper.t, Util.Id.t) => bool;
let tuple_delete_element: (Zipper.t, Util.Id.t) => option(Zipper.t);
let tuple_insert_element:
  (Zipper.t, Util.Id.t, string, Util.Direction.t) => option(Zipper.t);
let tuple_update_element: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let is_tuple_element: (Zipper.t, Util.Id.t) => bool;
let is_sequence_element: (Zipper.t, Util.Id.t) => bool;
let update_type_annotation: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let delete_binding: (Zipper.t, Util.Id.t) => option(Zipper.t);
let delete_body: (Zipper.t, Util.Id.t) => option(Zipper.t);
let insert_binding:
  (Zipper.t, Util.Id.t, string, Util.Direction.t) => option(Zipper.t);
/* Not used elsewhere yet; exported so they do not count as unused. */
let replace_tpat_by_id:
  (Util.Id.t, Language.TPat.t, Language.Exp.t) => Language.Exp.t;
let update_definition: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let update_body: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let update_pattern: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
let update_binding_clause: (Zipper.t, Util.Id.t, string) => option(Zipper.t);
