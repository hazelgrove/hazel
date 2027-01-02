let is_f_key: string => bool;
let primary_modifier: (Util.Key.sys, ~meta: 'a, ~ctrl: 'a) => 'a;
let meta: unit => string;
let mouse_modifier_chunk:
  Language.CoreSettings.t => Haz3lcore.Action.chunkiness;
let handle_key_event: Util.Key.t => option(Haz3lcore.Action.t);
