/* Interprets Hazel Cmd values (BuiltinsADT) as effects. */
type context = {inject: Language.DHExp.t => Ui_effect.t(unit)};
let run: (context, Language.DHExp.t) => Ui_effect.t(unit);
