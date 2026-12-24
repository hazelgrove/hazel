let result_of: Language.TermBase.exp_t => Language.TermBase.exp_t;
let editor_html: (Language.TermBase.exp_t, int) => Language.TermBase.exp_t;
let result_html: (Language.TermBase.exp_t, int) => Language.TermBase.exp_t;
let resume:
  (
    ~call_memo: Language.CallMemo.t=?,
    Language.TermBase.exp_t,
    Language.TermBase.exp_t
  ) =>
  result(Language.TermBase.exp_t, string);
let run:
  (~call_memo: Language.CallMemo.t=?, Language.TermBase.exp_t) =>
  result(Language.TermBase.exp_t, string);
