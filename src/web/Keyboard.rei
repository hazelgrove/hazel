let is_f_key: string => bool;
let meta: unit => string;
let mouse_modifier_chunk:
  Language.CoreSettings.t => Haz3lcore.Action.chunkiness;
let handle_key_event:
  (~has_shortcut: string => bool=?, Util.Key.t) => option(Haz3lcore.Action.t);
