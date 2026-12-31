module A = ShortcutAction;
module S = Language.BuiltinsADT.Shortcut;
let source: Lazy.t(Haz3lcore.PersistentZipper.t);
let expected_type: Language.Grammar.typ_t(Language.IdTagged.IdTag.t);
let overrides_of_value: Language.Exp.t => list((string, option(string)));
