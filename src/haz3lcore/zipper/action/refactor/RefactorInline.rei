/* Inline/feed/extract and alias refactorings, renames, explode/implode. */
let inline_matches: (Language.Pat.t, Language.Exp.t, Language.Exp.t) => bool;
let inline_let_impl: RefactorBase.impl;
let first_occurrence: (string, Language.Exp.t) => option(Language.Exp.t);
let binders_over: (Id.t, Language.Exp.t) => list(string);
let feed_site:
  (
    ~prefer_def_host: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~target: Id.t,
    Language.Exp.t
  ) =>
  option((Language.Exp.t, string, option(Id.t)));
type feed_plan =
  | Consume(Language.Exp.t)
  | Feed(Language.Exp.t, Language.Exp.t, Language.Exp.t);
let feed_plan:
  (
    ~prefer_def_host: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~target: Id.t,
    Language.Exp.t
  ) =>
  option(feed_plan);
let typ_mentions: (list(string), Language.Typ.t) => bool;
let contains_use: Language.Exp.t => bool;
let inline_alias_impl: RefactorBase.impl;
let count_typ_uses: (string, Language.Exp.t) => int;
let feed_let_impl: RefactorBase.impl;
let pat_unused: (~info_map: Language.Statics.Map.t, Language.Pat.t) => bool;
let remove_unused_let_impl: RefactorBase.impl;
let exp_ty:
  (~info_map: Language.Statics.Map.t, Language.Exp.t) =>
  option(Language.Typ.t);
let annotation_unambiguous:
  (~info_map: Language.Statics.Map.t, Language.Exp.t, Language.Typ.t) => bool;
let add_annotation_impl: RefactorBase.impl;
let extract_path:
  (~target: Id.t, Language.Exp.t) => option(list(Language.Exp.t));
let extract_let_impl: RefactorBase.impl;
let hit_rename: (Id.t, Language.Exp.t) => bool;
let rename_pairs:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  list((string, string));
let rename_free_impl: (string, string) => RefactorBase.impl;
let typ_extract_site:
  (~target: Id.t, Language.Exp.t) =>
  option((list(Language.Exp.t), Language.Typ.t));
let alias_extractable: (list(Language.Exp.t), Language.Typ.t) => bool;
let extract_alias_impl: RefactorBase.impl;
let x_reduced: Language.Exp.t => bool;
let explode_impl: RefactorBase.impl;
let implode_parent: (~y_id: Id.t, Language.Exp.t) => option(Id.t);
let implode_impl: RefactorBase.impl;
let rename_typ_pairs:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  list((string, string));
let rename_typ_free_impl: (string, string) => RefactorBase.impl;
