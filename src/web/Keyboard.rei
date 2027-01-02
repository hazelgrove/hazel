let meta: unit => string;
let mouse_modifier_chunk:
  Language.CoreSettings.t => Haz3lcore.Action.chunkiness;
let is_configured_shortcut:
  (
    ~overrides: list((string, option(string))),
    ~base_name: option(string),
    list(Util.Key.modifier),
    string
  ) =>
  bool;
let handle_key_event:
  (~overrides: list((string, option(string)))=?, Util.Key.t) =>
  option(Haz3lcore.Action.t);
