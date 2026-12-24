/* The key's entry, for what must leave it out. */
let key_string: string;
/* Remembers the API key for this browser, in an entry of its own. This is the
   only place that saves it: settings are saved, exported and imported without
   the key, so neither exporting nor importing a submission touches this
   entry. Importing a log to replay it does remove the key, with everything
   else saved (Editors.Store.reset). */
let save: Util.ApiKey.t => unit;
let remove: unit => unit;
let load: unit => Util.ApiKey.slot;
