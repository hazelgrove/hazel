/* Bridges the core-side HTML projector to the web-side AppStore: refs that
   web installs at startup (AppBridgeInstall) and that are inert until then.
   See AppBridge.re. */

/* Ensure the store holds an entry for this id bound to this app value. */
let ensure_app:
  ref((Language.Id.t, Language.DHExp.t, option(string)) => unit);
/* view_fn(model); None until built. */
let current_html: ref(Language.Id.t => option(Language.DHExp.t));
let dispatch: ref((Language.Id.t, Language.DHExp.t) => Ui_effect.t(unit));
/* Serialized model, when checkpointable. */
let checkpoint: ref(Language.Id.t => option(string));
/* Bumped when the store changes; an input to ProjectorView.ViewCache. */
let version: ref(int);
let bump: unit => unit;
