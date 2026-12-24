type context = {inject: Language.TermBase.exp_t => Ui_effect.t(unit)};
let run: (context, Language.TermBase.exp_t) => Ui_effect.t(unit);
