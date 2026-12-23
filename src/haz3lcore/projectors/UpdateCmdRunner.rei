let run:
  Language.TermBase.exp_t =>
  result((Language.TermBase.exp_t, list(SpliceStore.effect)), string);
let resume:
  (
    ~done_: list(SpliceStore.effect),
    Language.TermBase.exp_t,
    Language.TermBase.exp_t
  ) =>
  result((Language.TermBase.exp_t, list(SpliceStore.effect)), string);
let init_model:
  Language.TermBase.exp_t => result(Language.TermBase.exp_t, string);
/* ForeignRef((id, value)) ~> (id, value) */
let foreign_ref:
  Language.TermBase.exp_t => option((string, Language.TermBase.exp_t));
