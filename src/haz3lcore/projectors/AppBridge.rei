let ensure_app:
  ref((Uuidm.t, Language.TermBase.exp_t, option(string)) => unit);
let current_html: ref(Uuidm.t => option(Language.TermBase.exp_t));
let dispatch: ref((Uuidm.t, Language.TermBase.exp_t) => Ui_effect.t(unit));
let checkpoint: ref(Uuidm.t => option(string));
let version: ref(int);
let bump: unit => unit;
