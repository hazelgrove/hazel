let pending_checkpoints: Stdlib.Hashtbl.t(Uuidm.t, string);
let take_checkpoint: Uuidm.t => option(string);
let ensure_app:
  (~globals: Globals.t, Uuidm.t, Language.TermBase.exp_t, option(string)) =>
  unit;
let install: (~globals: Globals.t) => unit;
