let is_f_key: string => bool;
/* Shift-only F-key fallback for the debug console */
let debug_console_key: Util.Key.t => option(string);
let meta: unit => string;
let mouse_modifier_chunk:
  Language.CoreSettings.t => Haz3lcore.Action.chunkiness;
let handle_key_event: Util.Key.t => option(Haz3lcore.Action.t);
