type effect =
  | New(string, Language.TermBase.exp_t)
  | Set(string, Language.TermBase.exp_t)
  | Declare(string, Language.TermBase.typ_t);
let splice_ref:
  Language.TermBase.exp_t => option((string, Language.TermBase.exp_t));
let mk_ref: (string, Language.TermBase.exp_t) => Language.TermBase.exp_t;
let has_unwritable_string: Language.TermBase.exp_t => bool;
let code_of_exp:
  Language.TermBase.exp_t => result(Language.TermBase.exp_t, string);
let code_of_init:
  Language.TermBase.exp_t => result(Language.TermBase.exp_t, string);
let mk_splice: (Uuidm.t, Language.TermBase.exp_t) => Language.TermBase.exp_t;
let mk_typed_splice:
  (Uuidm.t, Language.TermBase.exp_t, Language.TermBase.typ_t) =>
  Language.TermBase.exp_t;
let typ_of_typ_value:
  Language.TermBase.exp_t => option(Language.TermBase.typ_t);
let declared_types:
  Language.TermBase.exp_t => list((string, Language.TermBase.typ_t));
let write_model:
  (
    ~effects: list(effect),
    ~existing: list(string),
    ~declared: list((string, Language.TermBase.typ_t))=?,
    Language.TermBase.exp_t
  ) =>
  Language.TermBase.exp_t;
let splice_ids:
  Language.Grammar.exp_t(Language.IdTagged.IdTag.t) => list(string);
