/* Remembers the API key for this browser, in an entry of its own. This is the
   only place that saves it: settings are saved, exported and imported without
   the key, so neither an export nor an import touches this entry. */
let save: Util.ApiKey.t => unit;
let load: unit => Util.ApiKey.slot;
