module A = ShortcutAction;
module S = Language.BuiltinsADT.Shortcut;
let projected_binding: S.binding => Language.Exp.t;
let exp_of_section: A.section => Language.Exp.t;
let shortcut_theme: unit => Language.Exp.t;
let source: Haz3lcore.PersistentZipper.t;
let expected_type: Language.Grammar.typ_t(Language.IdTagged.IdTag.t);
let entries_of: Language.Exp.t => list(Language.Exp.t);
let overrides_of_value: Language.Exp.t => list((string, option(string)));
