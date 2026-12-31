let key: (string, string) => string;
let save: (string, string, Agent.Persistent.t) => unit;
let load: (string, string) => option(Agent.Persistent.t);
let save_if_changed: (~autosave: bool, string, string, Agent.Model.t) => unit;
