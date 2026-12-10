let is_f_key: string => bool;
let meta: unit => string;
let mouse_modifier_chunk:
  Language.CoreSettings.t => Haz3lcore.Action.chunkiness;
let kbd_default_chunk: Haz3lcore.Action.chunkiness;
let kbd_modifier_chunk: Haz3lcore.Action.chunkiness;
let handle_key_event: Util.Key.t => option(Haz3lcore.Action.t);
