/* Installs the core-side bridge refs (Haz3lcore.AppBridge). */

/* The checkpoint the projector handed over for an app, removed once taken. */
let take_checkpoint: Language.Id.t => option(string);
let install: (~globals: Globals.t) => unit;
